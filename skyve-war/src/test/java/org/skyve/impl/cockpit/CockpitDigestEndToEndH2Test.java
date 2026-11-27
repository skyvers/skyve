package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Field;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.owasp.encoder.Encode;
import org.skyve.CORE;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.Mail;
import org.skyve.util.PushMessage;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests the email digest end to end over H2: messages are posted, and deleted, through the real messaging service
 * ({@link DefaultCockpit#messages()}) as real users who hold the cockpit role, and then the real reminder job
 * ({@code CockpitJob.execute}) sends the digest, captured by {@link CaptureMailService}. Nothing is faked between the
 * post and the email: the notifications are the ones posting wrote, and the digest reads the threads back through the
 * same service as the recipient.
 *
 * <p>The digest is sent only for notifications older than {@code cockpit.digestDelayMinutes}, so each test moves the
 * times of its messages and notifications back by SQL, as the plan's tests set times (no clock is added to the code).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitDigestEndToEndH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String HOME_URL = "https://skyve.test/app/";
	/** How far back each test moves its messages and notifications, beyond the digest's delay of 30 minutes. */
	private static final int AGE_MINUTES = 40;

	private final CockpitMessages messages = new DefaultCockpit().messages();
	private final CaptureMailService capture = new CaptureMailService();
	private User superUser;
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private int originalInterval;
	private int originalDelay;
	private boolean originalIncludesText;
	private String originalServerUrl;
	private String originalContext;
	private String originalHomeUri;
	private User alice;
	private User bob;
	private User carol;

	/**
	 * Gives the test customer the cockpit role, the digest its default settings and a home URL, captures mail, and
	 * makes three people with the cockpit role and an email address each.
	 */
	@BeforeEach
	void switchTheCockpitOnAndMakePeople() throws ReflectiveOperationException {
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
		// as at start-up: no customer's digest has run, and nobody has a push stream open
		lastDigestRuns().clear();
		PushMessage.RECEIVERS.clear();
		capture.install();
		alice = person("alice");
		bob = person("bobby");
		carol = person("carol");
	}

	/**
	 * Puts the settings, the mail service and the customer's roles back, and the thread's persistence, which the job
	 * closes, for the truncate after each test.
	 */
	@AfterEach
	void switchTheCockpitOff() {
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
		reopen();
	}

	/**
	 * Two direct messages from alice reach bob, who has no stream open, in one digest that names the conversation by
	 * alice's name and shows the latest message first, as typed: its markup and character references are text, and
	 * its line break a {@code <br>}. The digest marks the notifications posting wrote, so a later run sends nothing
	 * more.
	 */
	@Test
	void directMessagesReachTheRecipientOnceInADigestThatShowsTheLatestAsTyped() {
		String direct = direct(alice, bob);
		post(alice, direct, "Are you coming to the review?", List.of());
		String latest = "Bring <b>the</b> notes &amp; <script>alert(1)</script>\nthen lunch";
		post(alice, direct, latest, List.of());
		age();
		long before = System.currentTimeMillis() - 1000L;

		runJob();

		assertEquals(1, capture.getSent().size());
		Mail mail = capture.getLastSent();
		String body = Objects.requireNonNull(mail.getBody());
		String shown = Encode.forHtml(latest).replace("\n", "<br>");
		assertAll(() -> assertEquals(Set.of("bobby@skyve.test"), mail.getRecipientEmailAddresses()),
					() -> assertEquals("2 unread messages in Admin", mail.getSubject()),
					() -> assertTrue(body.contains("<h3>alice Contact</h3><p>2 unread</p>"), "named by the other person: " + body),
					() -> assertTrue(body.contains("<b>alice Contact</b> "), "the author: " + body),
					() -> assertTrue(body.contains(shown + "</p>"), "as typed: " + body),
					() -> assertFalse(body.toLowerCase().contains("<script"), body),
					() -> assertTrue(body.indexOf(shown) < body.indexOf("Are you coming to the review?"), "the latest first: " + body),
					() -> assertTrue(body.contains("<a href=\"" + HOME_URL + "?t=" + direct + "\">"), "a link to the conversation: " + body));
		List<Map<String, Object>> notifications = notificationsOf(bob);
		assertEquals(2, notifications.size());
		for (Map<String, Object> notification : notifications) {
			assertEquals(direct, notification.get("linkThreadId"));
			assertNull(notification.get("readTime"), "a digest does not read them");
			assertTrue(((Date) Objects.requireNonNull(notification.get("digestedTime"))).getTime() >= before, "marked when it was sent");
		}

		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size(), "each notification is in one digest only");
	}

	/**
	 * In a busy channel, chatter that mentions nobody notifies nobody, and a mention of bob reaches his digest alone:
	 * the conversation is named by the channel's title, encoded, its count is the one mention, and the chatter is
	 * not shown. The others are sent nothing.
	 */
	@Test
	void aMentionInABusyChannelIsTheOneMessageInTheMentionedPersonsDigest() {
		String channel = channel(alice, "Planning <&> review", bob, carol);
		for (int i = 1; i <= 4; i++) {
			post(carol, channel, "Chatter " + i, List.of());
			post(alice, channel, "Reply " + i, List.of());
		}
		post(alice, channel, "Can you check the totals, @bobby Contact?", List.of(bob.getId()));
		post(carol, channel, "Chatter after", List.of());
		age();

		runJob();

		assertEquals(1, capture.getSent().size(), "only bob was notified");
		Mail mail = capture.getLastSent();
		String body = Objects.requireNonNull(mail.getBody());
		assertAll(() -> assertEquals(Set.of("bobby@skyve.test"), mail.getRecipientEmailAddresses()),
					() -> assertEquals("1 unread message in Admin", mail.getSubject()),
					() -> assertTrue(body.contains("<p>You have 1 unread message in 1 conversation.</p>"), body),
					() -> assertTrue(body.contains("<h3>Planning &lt;&amp;&gt; review</h3><p>1 unread</p>"), body),
					() -> assertTrue(body.contains("Can you check the totals, @bobby Contact?"), body),
					() -> assertFalse(body.contains("Chatter"), body),
					() -> assertFalse(body.contains("Reply"), body),
					() -> assertEquals(1, notificationsOf(bob).size()),
					() -> assertTrue(notificationsOf(alice).isEmpty()),
					() -> assertTrue(notificationsOf(carol).isEmpty()));
	}

	/**
	 * A message deleted after its edit window is kept and hidden as deleted, not removed: bob's read of the thread
	 * shows it deleted, with no text. Its notification went with the delete, so bob's digest counts and shows only
	 * the message left, and never the deleted text.
	 */
	@Test
	void aMessageDeletedAfterTheWindowShowsAsDeletedAndIsNotInTheDigest() {
		String direct = direct(alice, bob);
		String deleted = post(alice, direct, "The first draft, to take back", List.of());
		post(alice, direct, "The final words", List.of());
		sql("update ADM_Message set createdTime = DATEADD('MINUTE', -20, createdTime) where bizId = '" + deleted + "'");
		assertEquals(200, as(alice, m -> m.delete(alice, deleted)).status());
		commitNow();
		age();

		Map<String, Object> page = answer(as(bob, m -> m.messages(bob, direct, null, null, 30)));
		Map<?, ?> hidden = ((List<?>) page.get("items")).stream()
															.map(Map.class::cast)
															.filter(item -> deleted.equals(item.get("id")))
															.findFirst()
															.orElseThrow();
		assertAll(() -> assertEquals(1L, count("select count(*) from ADM_MessageDeletion where messageId = '" + deleted + "'"), "hidden, not removed"),
					() -> assertEquals(1L, count("select count(*) from ADM_Message where bizId = '" + deleted + "'"), "the row is kept"),
					() -> assertEquals(Boolean.TRUE, hidden.get("deleted")),
					() -> assertNull(hidden.get("text")),
					() -> assertEquals(1, notificationsOf(bob).size(), "the deleted message's notification went with it"));

		runJob();

		assertEquals(1, capture.getSent().size());
		Mail mail = capture.getLastSent();
		String body = Objects.requireNonNull(mail.getBody());
		assertAll(() -> assertEquals("1 unread message in Admin", mail.getSubject()),
					() -> assertTrue(body.contains("<h3>alice Contact</h3><p>1 unread</p>"), body),
					() -> assertTrue(body.contains("The final words"), body),
					() -> assertFalse(body.contains("first draft"), body));
	}

	/**
	 * A direct conversation whose other person no longer exists is named after its kind in the recipient's language,
	 * not the job's: a German recipient's digest says "Direktnachricht".
	 */
	@Test
	void aDirectConversationWhoseOtherPersonIsGoneIsNamedInTheRecipientsLanguage() {
		String direct = direct(alice, bob);
		post(alice, direct, "Auf Wiedersehen", List.of());
		age();
		sql("delete from ADM_SecurityUserRole where parent_id = '" + alice.getId() + "'");
		sql("delete from ADM_SecurityUser where bizId = '" + alice.getId() + "'");
		// bob takes the customer's language; the job's own user has none
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		String originalLanguageTag = customer.getLanguageTag();
		customer.setLanguageTag("de");
		try {
			runJob();
		}
		finally {
			customer.setLanguageTag(originalLanguageTag);
		}

		assertEquals(1, capture.getSent().size());
		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertAll(() -> assertTrue(body.startsWith("<div lang=\"de\""), body),
					() -> assertTrue(body.contains("<h3>Direktnachricht</h3>"), body));
	}

	/**
	 * Makes a person who can use the cockpit: a security user with the cockpit role and an email address, committed,
	 * resolved as the servlet and the digest resolve one (a real user, never a super user).
	 */
	private static User person(String name) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(name);
		Contact contact = Objects.requireNonNull(user.getContact());
		contact.setName(name + " Contact");
		contact.setEmail1(name + "@skyve.test");
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(null);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		user.addRolesElement(role);
		user = CORE.getPersistence().save(user);
		String id = user.getBizId();
		commitNow();
		User result = Objects.requireNonNull(new CockpitEligibility(CUSTOMER).recipient(id), name);
		assertFalse(result instanceof SuperUser, name);
		return result;
	}

	/**
	 * Calls the messaging service as a user, on the thread's persistence, as the servlet does.
	 */
	private <T> T as(User user, Function<CockpitMessages, T> call) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(user);
		try {
			return call.apply(messages);
		}
		finally {
			persistence.setUser(superUser);
		}
	}

	/**
	 * Makes the direct thread of two people, committed.
	 */
	private String direct(User from, User to) {
		String result = (String) answer(as(from, m -> m.createThread(from, Kind.direct, null, List.of(to.getId())))).get("id");
		commitNow();
		return result;
	}

	/**
	 * Makes a channel owned by its creator, with members, committed.
	 */
	private String channel(User owner, String title, User... members) {
		List<String> ids = new ArrayList<>(members.length);
		for (User member : members) {
			ids.add(member.getId());
		}
		String result = (String) answer(as(owner, m -> m.createThread(owner, Kind.channel, title, ids))).get("id");
		commitNow();
		return result;
	}

	/**
	 * Posts a message as its author, committed as the servlet commits a post.
	 *
	 * @return	The message's id.
	 */
	private String post(User author, String threadId, String text, List<String> mentionedUserIds) {
		Map<String, Object> posted = answer(as(author, m -> m.post(author, threadId, null, text, mentionedUserIds, null)));
		commitNow();
		return (String) ((Map<?, ?>) posted.get("message")).get("id");
	}

	/**
	 * Returns a call's answer, failing when the call was refused.
	 */
	private static Map<String, Object> answer(CockpitResult<Map<String, Object>> result) {
		assertEquals(200, result.status(), result.error());
		return Objects.requireNonNull(result.answer());
	}

	/**
	 * Moves every message and notification back by {@value #AGE_MINUTES} minutes, so that the digest is due for them.
	 */
	private static void age() {
		sql("update ADM_Message set createdTime = DATEADD('MINUTE', -" + AGE_MINUTES + ", createdTime)");
		sql("update ADM_Notification set createdTime = DATEADD('MINUTE', -" + AGE_MINUTES + ", createdTime)");
	}

	/**
	 * Returns a recipient's notifications, each with its thread, read and digest times.
	 */
	private static List<Map<String, Object>> notificationsOf(User recipient) {
		List<Map<String, Object>> result = new ArrayList<>();
		for (Object[] row : CORE.getPersistence()
								.newSQL("select linkThreadId, readTime, digestedTime from ADM_Notification where recipientUserId = :userId")
								.putParameter("userId", recipient.getId(), false)
								.tupleResults()) {
			Map<String, Object> notification = new HashMap<>();
			notification.put("linkThreadId", row[0]);
			notification.put("readTime", row[1]);
			notification.put("digestedTime", row[2]);
			result.add(notification);
		}
		return result;
	}

	private static long count(String query) {
		Number result = CORE.getPersistence().newSQL(query).scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * Runs a statement and commits it.
	 */
	private static void sql(String statement) {
		CORE.getPersistence().newSQL(statement).execute();
		commitNow();
	}

	/**
	 * Commits the thread's transaction, so that the job's transactions see it, and begins another.
	 */
	private static void commitNow() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Runs the job as Quartz runs one scheduled by hand, working out the customers with cockpit roles itself, and
	 * re-establishes the thread's persistence, which the job closes.
	 */
	private void runJob() {
		new CockpitJob().execute(null);
		reopen();
	}

	private void reopen() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(superUser);
		persistence.begin();
	}

	/**
	 * Returns the job's map of when each customer's digest last ran, which it keeps in a private field for the life
	 * of the node.
	 */
	@SuppressWarnings({"unchecked", "java:S3011"}) // the job keeps the times privately; tests start from start-up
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
}
