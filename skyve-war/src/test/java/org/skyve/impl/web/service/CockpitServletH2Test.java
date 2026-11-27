package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.security.Principal;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.dataaccess.sql.SQLDataAccess;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.TimeoutException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.domain.AdminDocument;
import modules.admin.User.UserExtension;
import modules.admin.domain.UserRole;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import util.AbstractH2TestTruncate;

/**
 * Tests {@link CockpitServlet} through the real servlet and the real cockpit service: who is refused, that one user
 * cannot reach another's notifications or reminders by any call, every call's JSON shape, paging with equal times,
 * "Remind me again" and its refusals, and the push after each change's commit.
 */
@SuppressWarnings({ "java:S5960", "java:S1192" }) // assertions and repeated JSON keys are test-only
class CockpitServletH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String JSON_TYPE = "application/json";
	private static final String NOTIFICATION_KEYS = "[id, kind, title, text, link, from, created, read]";
	private static final String REMINDER_KEYS = "[id, due, text, about, fired]";

	private User superUser;
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private UserImpl alice;
	private UserImpl bob;

	@BeforeEach
	void switchTheCockpitOn() {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		PushMessage.RECEIVERS.clear();
		alice = user("alice", "groupA", true);
		bob = user("bob", "groupB", true);
	}

	@AfterEach
	void switchTheCockpitOff() {
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		CockpitStaticSingleton.setDefault();
		PushMessage.RECEIVERS.clear();
		reopen();
	}

	// ======== who is refused ========

	@Test
	void aRequestWithNoPrincipalIsRefusedForEveryCall() throws Exception {
		for (Call call : everyCall("n1", "r1")) {
			Answer answer = new Request(call.method, call.path).session(alice).body(call.body).send();
			assertRefused(answer, call.toString());
		}
	}

	@Test
	void theCustomersPublicUserIsRefusedEvenWithAPrincipal() throws Exception {
		UserImpl publicUser = user("public." + System.nanoTime(), null, true);
		makePublicUser(publicUser.getName());

		for (Call call : everyCall("n1", "r1")) {
			assertRefused(new Request(call.method, call.path).as(publicUser).body(call.body).send(), call.toString());
		}
	}

	/**
	 * A public-user check that fails fails the request, with a 500 and a rollback, rather than take the user for an
	 * ordinary one (plan decision 65).
	 */
	@Test
	void aPublicUserCheckThatFailsAnswers500AndChangesNothing() throws Exception {
		Notification unread = commit(notification(alice, Kind.system, "Unread", minutesAgo(1), null));
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository failing = spy(original);
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);
		ProvidedRepositoryFactory.set(failing);
		Answer counts;
		Answer markAllRead;
		try {
			counts = new Request("GET", "/counts").as(alice).send();
			markAllRead = new Request("POST", "/notifications/read").as(alice).json("{}").send();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		for (Answer answer : List.of(counts, markAllRead)) {
			assertEquals(500, answer.status, answer.body);
			assertTrue(answer.body.startsWith("{\"error\":\"An error occurred while processing your request. Reference: "), answer.body);
		}
		Notification after = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																					AppConstants.NOTIFICATION_DOCUMENT_NAME,
																					unread.getBizId()));
		assertNull(after.getReadTime(), "nothing was marked read");
	}

	@Test
	void aUserWithoutACockpitRoleIsRefused() throws Exception {
		UserImpl carol = user("carol", null, false);

		for (Call call : everyCall("n1", "r1")) {
			assertRefused(new Request(call.method, call.path).as(carol).body(call.body).send(), call.toString());
		}
	}

	/**
	 * The public user is refused from its principal alone: a request with no session gets none, and one whose session
	 * holds no user is given none, so no login is recorded for it either.
	 */
	@Test
	void thePublicUserIsRefusedBeforeItsUserIsEstablished() throws Exception {
		UserImpl publicUser = user("public." + System.nanoTime(), null, true);
		makePublicUser(publicUser.getName());

		Answer noSession = new Request("GET", "/counts").as(publicUser).noSession().send();
		Answer noSessionUser = new Request("GET", "/counts").as(publicUser).sessionUser(null).send();

		assertRefused(noSession, "the public user, with no session");
		verify(noSession.request, never()).getSession(true);
		assertRefused(noSessionUser, "the public user, with a session that holds no user");
		HttpSession session = Objects.requireNonNull(noSessionUser.request.getSession(false));
		assertNull(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME), "no session user was established");
	}

	@Test
	void aPrincipalWithNoNameIsRefused() throws Exception {
		assertRefused(new Request("GET", "/counts").asNoName(alice).send(), "a principal with no name");
	}

	/**
	 * A session user who is someone else (here without a cockpit role), a session with no user, and no session at all,
	 * all go on to establish the principal's user, who can use the cockpit.
	 */
	@Test
	void aSessionUserWhoIsNotThePrincipalsOrNoneDoesNotSettleTheRequest() throws Exception {
		persist(alice);
		UserImpl carol = user("carol", null, false);

		Answer someoneElse = new Request("GET", "/counts").as(alice).sessionUser(carol).send();
		Answer noUser = new Request("GET", "/counts").as(alice).sessionUser(null).send();
		Answer noSession = new Request("GET", "/counts").as(alice).noSession().send();

		for (Answer answer : List.of(someoneElse, noUser, noSession)) {
			assertEquals(200, answer.status, answer.body);
			assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", answer.body);
		}
	}

	@Test
	void theUsersOfACustomerWithNoCockpitRolesAreRefused() throws Exception {
		cockpitRoles.remove(COCKPIT_ROLE);

		for (Call call : everyCall("n1", "r1")) {
			assertRefused(new Request(call.method, call.path).as(alice).body(call.body).send(), call.toString());
		}
	}

	@Test
	void aSessionThatIsNoLongerTheUsersIsRefused() throws Exception {
		Answer answer = new Request("GET", "/counts").as(alice).unregistered().send();

		assertRefused(answer, "an unregistered session");
	}

	@Test
	void anotherUsersNotificationOrReminderIsNotFoundByAnyCall() throws Exception {
		Notification notification = commit(notification(bob, Kind.reminder, "Bob's", minutesAgo(5), null));
		Reminder reminder = commit(reminder(bob, "Bob's reminder", minutesAgo(-60)));

		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
		assertEquals(List.of(), items(new Request("GET", "/notifications").as(alice).send()));
		assertEquals(List.of(), items(new Request("GET", "/reminders").as(alice).send()));
		assertNotFound(new Request("POST", "/notifications/" + notification.getBizId() + "/read").as(alice).json("{}").send());
		assertNotFound(new Request("POST", "/notifications/" + notification.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\"}").send());
		assertNotFound(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + reminder.getBizId() + "\",\"due\":\"" + iso(minutesAgo(-30)) + "\",\"text\":\"Mine now\",\"about\":null}").send());
		assertNotFound(new Request("POST", "/reminders/" + reminder.getBizId() + "/delete").as(alice).json("{}").send());
		new Request("POST", "/notifications/read").as(alice).json("{}").send();

		Persistence p = CORE.getPersistence();
		Notification bobsNotification = Objects.requireNonNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, notification.getBizId()));
		assertNull(bobsNotification.getReadTime(), "Alice marked none of Bob's notifications read");
		Reminder bobsReminder = Objects.requireNonNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, reminder.getBizId()));
		assertEquals("Bob's reminder", bobsReminder.getText());
		assertEquals(0L, count("{admin.Reminder}", "ownerUserId", alice), "Alice did not remind herself from Bob's notification");
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(bob).send().body);
	}

	@Test
	void aPostThatIsNotJsonIsRefusedWith415() throws Exception {
		Answer textPlain = new Request("POST", "/notifications/read").as(alice).body("{}").contentType("text/plain").send();
		Answer none = new Request("POST", "/notifications/read").as(alice).body("{}").contentType(null).send();
		Answer withCharset = new Request("POST", "/notifications/read").as(alice).body("{}").contentType("Application/JSON; charset=UTF-8").send();

		assertEquals(415, textPlain.status);
		assertEquals("{\"error\":\"The cockpit takes JSON.\"}", textPlain.body);
		assertEquals(415, none.status);
		assertEquals(200, withCharset.status);
	}

	@Test
	void methodsOtherThanGetAndPostAndUnknownCallsAreRefused() throws Exception {
		Answer put = new Request("PUT", "/counts").as(alice).send();
		Answer unknownGet = new Request("GET", "/nothing").as(alice).send();
		Answer unknownPost = new Request("POST", "/notifications/n1/nothing").as(alice).json("{}").send();
		Answer noPath = new Request("GET", null).as(alice).send();

		assertEquals(405, put.status);
		assertEquals("GET, POST", put.headers.get("Allow"));
		assertEquals("{\"error\":\"There is no such cockpit call.\"}", put.body);
		assertEquals(404, unknownGet.status);
		assertEquals("{\"error\":\"There is no such cockpit call.\"}", unknownGet.body);
		assertEquals(404, unknownPost.status);
		assertEquals("{\"error\":\"There is no such cockpit call.\"}", unknownPost.body);
		assertEquals(404, noPath.status);
		assertEquals("{\"error\":\"There is no such cockpit call.\"}", noPath.body);
	}

	/**
	 * The messages are i18n keys, answered in the user's language: here German, from a refusal before the user is
	 * established (the CSRF check, a method), a refusal of a user without the cockpit, a call's own failure, and
	 * validation failures from the servlet and from DefaultCockpit.
	 */
	@Test
	void aUserWhoseLanguageIsNotEnglishGetsTheMessagesTranslated() throws Exception {
		alice.setLanguageTag("de");
		UserImpl carol = user("carol", null, false);
		carol.setLanguageTag("de");

		Answer wrongToken = new Request("POST", "/notifications/read").as(alice).token("wrong").json("{}").send();
		Answer put = new Request("PUT", "/counts").as(alice).send();
		Answer refused = new Request("GET", "/counts").as(carol).send();
		Answer unknown = new Request("GET", "/nothing").as(alice).send();
		Answer noDue = new Request("POST", "/reminders").as(alice).json("{\"text\":\"No due\"}").send();
		Notification fired = commit(notification(alice, Kind.reminder, "Fired", minutesAgo(5), null));
		Notification mention = commit(notification(alice, Kind.mention, "Mention", minutesAgo(5), null));
		Answer past = new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"" + iso(minutesAgo(1)) + "\"}").send();
		Answer notAReminder = new Request("POST", "/notifications/" + mention.getBizId() + "/remind").as(alice)
								.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\"}").send();

		assertEquals("Die Seite ist veraltet. Laden Sie sie neu und versuchen Sie es erneut.", json(wrongToken).get("error"));
		assertEquals("Diesen Cockpit-Aufruf gibt es nicht.", json(put).get("error"));
		assertEquals("Sie k\u00F6nnen das Cockpit nicht verwenden.", json(refused).get("error"));
		assertEquals("Diesen Cockpit-Aufruf gibt es nicht.", json(unknown).get("error"));
		assertEquals("Eine Erinnerung braucht einen F\u00E4lligkeitszeitpunkt.", json(noDue).get("error"));
		// DefaultCockpit's own validation messages
		assertEquals("Eine Erinnerung muss in der Zukunft f\u00E4llig sein.", json(past).get("error"));
		assertEquals("Nur eine Erinnerung kann Sie erneut erinnern.", json(notAReminder).get("error"));
	}

	@Test
	void anUnexpectedFailureAnswers500WithAReferenceAndNoInternals() throws Exception {
		InternalCockpit broken = mock(InternalCockpit.class);
		doThrow(new IllegalStateException("secret internals")).when(broken).countUnreadNotifications(org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(broken);

		Answer answer = new Request("GET", "/counts").as(alice).send();

		assertEquals(500, answer.status);
		assertTrue(answer.body.startsWith("{\"error\":\"An error occurred while processing your request. Reference: "), answer.body);
		assertFalse(answer.body.contains("secret"), answer.body);
	}

	/**
	 * A failure Skyve explains, such as an optimistic lock failure when the reminder job fired the reminder between the
	 * request's read and its save, answers 409 with the cockpit's message, not 500.
	 */
	@Test
	void aReminderChangedMeanwhileAnswers409() throws Exception {
		Reminder reminder = commit(reminder(alice, "Mine", minutesAgo(-60)));
		InternalCockpit locking = mock(InternalCockpit.class);
		when(locking.getReminder(org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.eq(reminder.getBizId()))).thenReturn(reminder);
		OptimisticLock lock = new OptimisticLock("job", new java.util.Date());
		doThrow(new OptimisticLockException(superUser, OptimisticLockException.OperationType.update, lock))
				.when(locking).saveReminder(org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(locking);
		Receiver receiver = receiver(alice);

		Answer answer = new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + reminder.getBizId() + "\",\"due\":\"" + iso(minutesAgo(-30)) + "\",\"text\":\"Moved\"}").send();

		assertEquals(409, answer.status, answer.body);
		assertEquals("{\"error\":\"That changed while you were working on it. Look again and try again.\"}", answer.body);
		assertTrue(receiver.messages.isEmpty());
	}

	/**
	 * Only an optimistic lock failure answers 409: another failure Skyve explains (here a database timeout) is the
	 * server's, so it answers 500 with a support reference, as any unexpected failure does.
	 */
	@Test
	void aFailureThatIsNotAnOptimisticLockAnswers500() throws Exception {
		InternalCockpit timingOut = mock(InternalCockpit.class);
		doThrow(new TimeoutException()).when(timingOut).countUnreadNotifications(org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(timingOut);

		Answer answer = new Request("GET", "/counts").as(alice).send();

		assertEquals(500, answer.status, answer.body);
		assertTrue(answer.body.startsWith("{\"error\":\"An error occurred while processing your request. Reference: "), answer.body);
	}

	/**
	 * An Error (which no catch takes) after a save rolls the request back as it propagates, as the reminder job does,
	 * rather than commit what was done before it.
	 */
	@Test
	void anErrorAfterASaveRollsTheRequestBack() throws Exception {
		InternalCockpit failing = mock(InternalCockpit.class);
		doAnswer(invocation -> {
			CORE.getPersistence().save(notification(alice, Kind.system, "Saved before the error", minutesAgo(1), null));
			throw new AssertionError("test: an error after a save");
		}).when(failing).markAllNotificationsRead(org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(failing);
		Request request = new Request("POST", "/notifications/read").as(alice).json("{}");

		AssertionError error = assertThrows(AssertionError.class, request::send);

		assertEquals("test: an error after a save", error.getMessage());
		try (SQLDataAccess sql = EXT.newSQLDataAccess()) {
			Number saved = sql.newSQL("select count(*) from ADM_Notification where recipientUserId = :userId")
								.putParameter("userId", alice.getId(), false)
								.scalarResult(Number.class);
			assertEquals(0, Objects.requireNonNull(saved).intValue(), "nothing was committed");
		}
	}

	@Test
	void aValidationFailureAnswers400WithAllItsMessages() throws Exception {
		InternalCockpit refusing = mock(InternalCockpit.class);
		doThrow(new ValidationException(List.of(new Message("First problem."), new Message("Second problem."))))
				.when(refusing).countUnreadNotifications(org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(refusing);

		assertBadRequest(new Request("GET", "/counts").as(alice).send(), "First problem. Second problem.");
	}

	/** The panel shows the error as text, so a message's markup is reduced to its text and its entities decoded. */
	@Test
	void aValidationFailureAnswersItsMessageAsPlainText() throws Exception {
		InternalCockpit refusing = mock(InternalCockpit.class);
		doThrow(new ValidationException(new Message("It's <b>refused</b> for " + OWASP.escapeHtml("x<y & z"))))
				.when(refusing).countUnreadNotifications(org.mockito.ArgumentMatchers.any());
		CockpitStaticSingleton.set(refusing);

		assertBadRequest(new Request("GET", "/counts").as(alice).send(), "It's refused for x<y & z");
	}

	@Test
	void aPostWithoutTheSessionsCsrfTokenIsRefusedForEveryPostCallAndChangesNothing() throws Exception {
		Notification notification = commit(notification(alice, Kind.reminder, "Unread", minutesAgo(5), null));
		Reminder reminder = commit(reminder(alice, "Kept", minutesAgo(-60)));
		Receiver receiver = receiver(alice);

		for (Call call : everyCall(notification.getBizId(), reminder.getBizId())) {
			if ("POST".equals(call.method)) {
				for (String header : new String[] {null, "wrong", ""}) {
					Answer answer = new Request(call.method, call.path).as(alice).json(call.body).token(header).send();
					assertEquals(403, answer.status, call + " with " + header);
					assertEquals("{\"error\":\"The page is out of date. Reload it and try again.\"}", answer.body, call.toString());
					assertEquals(answer.sessionToken, answer.headers.get("X-CSRF-TOKEN"), call.toString());
				}
			}
		}

		assertTrue(receiver.messages.isEmpty());
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
		assertEquals(List.of(reminder.getBizId()), ids(items(new Request("GET", "/reminders").as(alice).send())));
		assertEquals("Kept", items(new Request("GET", "/reminders").as(alice).send()).get(0).get("text"));
	}

	@Test
	void aPostWithTheSessionsCsrfTokenWorks() throws Exception {
		Notification notification = commit(notification(alice, Kind.system, "Unread", minutesAgo(5), null));

		Answer answer = new Request("POST", "/notifications/" + notification.getBizId() + "/read").as(alice).json("{}").send();

		assertEquals(200, answer.status, answer.body);
		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
	}

	@Test
	void aGetNeedsNoCsrfToken() throws Exception {
		for (Call call : everyCall("n1", "r1")) {
			if ("GET".equals(call.method)) {
				Answer answer = new Request(call.method, call.path).as(alice).token(null).send();
				assertEquals(200, answer.status, call.toString());
			}
		}
	}

	@Test
	void everyResponseCarriesTheSessionsCsrfToken() throws Exception {
		List<Answer> answers = new ArrayList<>();
		for (Call call : everyCall("n1", "r1")) {
			answers.add(new Request(call.method, call.path).as(alice).body(call.body).send());
			answers.add(new Request(call.method, call.path).session(alice).body(call.body).send());
		}
		answers.add(new Request("PUT", "/counts").as(alice).send());
		answers.add(new Request("GET", "/nothing").as(alice).send());
		answers.add(new Request("POST", "/notifications/read").as(alice).body("{}").contentType("text/plain").send());

		for (Answer answer : answers) {
			assertNotNull(answer.sessionToken);
			assertEquals(answer.sessionToken, answer.headers.get("X-CSRF-TOKEN"), answer.status + " " + answer.body);
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"), answer.status + " " + answer.body);
		}
	}

	@Test
	void aRequestWithNoSessionGetsNoTokenAndIsRefused() throws Exception {
		Answer get = new Request("GET", "/counts").noSession().send();
		Answer post = new Request("POST", "/notifications/read").noSession().json("{}").send();

		assertRefused(get, "a GET with no session");
		assertEquals(403, post.status);
		assertEquals("{\"error\":\"The page is out of date. Reload it and try again.\"}", post.body);
		for (Answer answer : List.of(get, post)) {
			assertNull(answer.headers.get("X-CSRF-TOKEN"));
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"));
		}
	}

	/**
	 * The cockpit is a reviewed exclusion from UX/UI emulation (docs/theme-resolution.md): no call reads the request's
	 * UX/UI selection or the user agent it would be chosen from.
	 */
	@Test
	void noCallConsultsTheUxUiSelection() throws Exception {
		Notification notification = commit(notification(alice, Kind.reminder, "Fired", minutesAgo(5), null));
		Reminder reminder = commit(reminder(alice, "Kept", minutesAgo(-60)));
		for (Call call : everyCall(notification.getBizId(), reminder.getBizId())) {
			Answer answer = new Request(call.method, call.path).as(alice).body(call.body).send();
			assertTrue(answer.status < 300, call + " " + answer.body);
			verify(answer.request, never()).getHeader("User-Agent");
			verify(answer.request, never()).getAttribute(UserAgent.class.getName() + ".selection");
		}
	}

	@Test
	void theSameUserIdInAnotherCustomerIsAnotherUser() throws Exception {
		// a user of the demo customer that happens to have Alice's id
		UserImpl elsewhere = user("alice", null, true);
		elsewhere.setId(alice.getId());
		elsewhere.setCustomerName("demo");
		Notification notification = commit(notification(elsewhere, Kind.reminder, "Elsewhere", minutesAgo(5), null));
		Reminder reminder = commit(reminder(elsewhere, "Elsewhere", minutesAgo(-60)));
		assertEquals("demo", notification.getBizCustomer());
		assertEquals("demo", reminder.getBizCustomer());

		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
		assertEquals(List.of(), items(new Request("GET", "/notifications").as(alice).send()));
		assertEquals(List.of(), items(new Request("GET", "/reminders").as(alice).send()));
		assertNotFound(new Request("POST", "/notifications/" + notification.getBizId() + "/read").as(alice).json("{}").send());
		assertNotFound(new Request("POST", "/notifications/" + notification.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\"}").send());
		assertNotFound(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + reminder.getBizId() + "\",\"due\":\"" + iso(minutesAgo(-30)) + "\",\"text\":\"Mine\",\"about\":null}").send());
		assertNotFound(new Request("POST", "/reminders/" + reminder.getBizId() + "/delete").as(alice).json("{}").send());
		new Request("POST", "/notifications/read").as(alice).json("{}").send();
		Notification untouched = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, notification.getBizId()));
		assertNull(untouched.getReadTime());
	}

	@Test
	void aBodyThatIsTooLargeOrNestedTooDeepIsRefused() throws Exception {
		String due = iso(minutesAgo(-60));
		Answer declared = new Request("POST", "/reminders").as(alice).json("{}").contentLength(65537).send();
		Answer large = new Request("POST", "/reminders").as(alice)
							.json("{\"due\":\"" + due + "\",\"text\":\"" + "x".repeat(70_000) + "\"}").send();
		Answer deep = new Request("POST", "/reminders").as(alice)
							.json("{\"due\":\"" + due + "\",\"text\":\"Deep\",\"about\":" + "[".repeat(20_000) + "]".repeat(20_000) + "}").send();
		Answer bracketsInText = new Request("POST", "/reminders").as(alice)
							.json("{\"due\":\"" + due + "\",\"text\":\"[[[[[[[[[[ {{{{{{{{{{ \\\" [[[[[[\",\"about\":null}").send();

		assertEquals(413, declared.status);
		assertEquals("{\"error\":\"The request is too large.\"}", declared.body);
		assertEquals(413, large.status);
		assertBadRequest(deep, "The request is not valid.");
		// shapes Skyve's lenient parser reads but a bracket count would not: a single-quoted string, stray closers and an
		// unquoted key with a quote in it, each 30,000 deep; the parser refuses each past its nesting limit, a 400
		String nested = "[".repeat(30_000);
		for (String body : new String[] {"['\"'," + nested, "{\"a\":1," + "]".repeat(15_000) + "[".repeat(15_005), "{a\"b:" + nested}) {
			assertBadRequest(new Request("POST", "/reminders").as(alice).json(body).send(), "The request is not valid.");
		}
		assertEquals(200, bracketsInText.status, bracketsInText.body);
		assertEquals("[[[[[[[[[[ {{{{{{{{{{ \" [[[[[[", json(bracketsInText).get("text"));
	}

	@Test
	void aCharsetOtherThanUtf8OrAnIdLongerThanABizIdIsRefused() throws Exception {
		String due = iso(minutesAgo(-60));
		String tooLong = "x".repeat(37);

		for (String charset : new String[] {"bogus", "not a name!", "ISO-8859-1"}) {
			assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"t\"}").charset(charset).send(),
								"The request is not valid.");
		}
		assertBadRequest(new Request("POST", "/reminders").as(alice)
							.json("{\"due\":\"" + due + "\",\"text\":\"t\",\"about\":{\"module\":\"admin\",\"document\":\"Contact\",\"bizId\":\"" + tooLong + "\"}}").send(),
							"The request is not valid.");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"id\":\"" + tooLong + "\",\"due\":\"" + due + "\",\"text\":\"t\"}").send(),
							"The request is not valid.");
		Answer utf8 = new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"\u00e9t\u00e9 \u20ac\"}").charset("utf-8").send();
		assertEquals(200, utf8.status, utf8.body);
		assertEquals("\u00e9t\u00e9 \u20ac", json(utf8).get("text"), "the body is read as UTF-8");
	}

	@Test
	void aTimeIsTakenUpToTenYearsAhead() throws Exception {
		String nineYears = OffsetDateTime.now(ZoneOffset.UTC).plusYears(9).truncatedTo(ChronoUnit.SECONDS).toInstant().toString();
		Answer answer = new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + nineYears + "\",\"text\":\"t\"}").send();

		assertEquals(200, answer.status, answer.body);
		assertEquals(nineYears, json(answer).get("due"));
	}

	@Test
	void aTimeOutOfRangeIsRefused() throws Exception {
		String elevenYears = OffsetDateTime.now(ZoneOffset.UTC).plusYears(11).toInstant().toString();
		for (String time : new String[] {"+999999999-12-31T23:59:59Z", "9999-12-31T23:59:59Z", elevenYears}) {
			assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + time + "\",\"text\":\"t\"}").send(),
								"A reminder can be due at most 10 years ahead.");
			assertBadRequest(new Request("GET", "/notifications").as(alice).parameter("before", time).parameter("beforeId", "n1").send(), "The page asked for is not valid.");
		}
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"1969-12-31T23:59:59Z\",\"text\":\"t\"}").send(),
							"A reminder needs a due time.");
		assertBadRequest(new Request("GET", "/notifications").as(alice).parameter("before", "1969-12-31T23:59:59Z").parameter("beforeId", "n1").send(), "The page asked for is not valid.");
		Notification fired = commit(notification(alice, Kind.reminder, "Fired", minutesAgo(5), null));
		assertBadRequest(new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice).json("{\"due\":\"" + elevenYears + "\"}").send(),
							"A reminder can be due at most 10 years ahead.");
	}

	@Test
	void aNestedClassInABodyIsNotLoadedEither() throws Exception {
		Answer answer = new Request("POST", "/reminders").as(alice)
				.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"Plain\",\"about\":{\"class\":\"java.lang.Thread\"," +
						"\"module\":\"admin\",\"document\":\"Contact\",\"bizId\":\"c1\",\"bizKey\":\"K\"}}").send();

		assertEquals(200, answer.status, answer.body);
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "K"), json(answer).get("about"));
	}

	@Test
	void aUserCanHaveOnlySoManyRemindersThatHaveNotFired() throws Exception {
		Persistence p = CORE.getPersistence();
		Timestamp later = minutesAgo(-60);
		Reminder first = null;
		for (int i = 0; i < Cockpit.MAX_UNFIRED_REMINDERS; i++) {
			Reminder reminder = p.save(reminder(alice, "Reminder " + i, later));
			if (first == null) {
				first = reminder;
			}
		}
		// fired more than a day ago, so its notification no longer counts towards the cap
		Notification fired = p.save(notification(alice, Kind.reminder, "Fired", minutesAgo(25 * 60), null));
		commit(fired);
		String due = iso(minutesAgo(-30));
		String tooMany = "You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.";

		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"201st\"}").send(), tooMany);
		assertBadRequest(new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice).json("{\"due\":\"" + due + "\"}").send(), tooMany);
		Answer update = new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + Objects.requireNonNull(first).getBizId() + "\",\"due\":\"" + due + "\",\"text\":\"Updated\"}").send();

		assertEquals(200, update.status, update.body);
		assertEquals(Cockpit.MAX_UNFIRED_REMINDERS, items(new Request("GET", "/reminders").as(alice).send()).size());

		// in the user's language
		alice.setLanguageTag("de");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"201st\"}").send(),
							"Sie haben 200 Erinnerungen, einschlie\u00DFlich der in den letzten 24 Stunden ausgel\u00F6sten. " +
							"L\u00F6schen Sie eine oder warten Sie, bevor Sie eine weitere hinzuf\u00FCgen.");
	}

	@Test
	void aPageIs20ByDefaultAndAtMost100() throws Exception {
		Persistence p = CORE.getPersistence();
		for (int i = 0; i <= 100; i++) {
			p.save(notification(alice, Kind.system, "Notification " + i, minutesAgo(i + 1L), null));
		}
		p.commit(false);
		p.evictAllCached();
		p.begin();

		Answer byDefault = new Request("GET", "/notifications").as(alice).send();
		Answer capped = new Request("GET", "/notifications").as(alice).parameter("limit", "1000").send();

		assertEquals(20, items(byDefault).size());
		assertEquals(Boolean.TRUE, json(byDefault).get("more"));
		assertEquals(100, items(capped).size());
		assertEquals(Boolean.TRUE, json(capped).get("more"));
	}

	// ======== the calls ========

	@Test
	void countsAreTheUsersUnreadNotifications() throws Exception {
		commit(notification(alice, Kind.system, "one", minutesAgo(3), null));
		commit(notification(alice, Kind.system, "two", minutesAgo(2), null));
		commit(notification(alice, Kind.system, "read", minutesAgo(1), minutesAgo(1)));

		Answer answer = new Request("GET", "/counts").as(alice).send();

		assertEquals(200, answer.status);
		assertEquals(JSON_TYPE, answer.contentType);
		assertEquals("{\"activity\":2,\"messages\":0,\"inbox\":0}", answer.body);
	}

	@Test
	void notificationsAreInThePlansShape() throws Exception {
		Timestamp created = minutesAgo(10);
		Notification toRecord = notification(alice, Kind.mention, "Mentioned", created, null);
		toRecord.setText("in Timesheet 12");
		toRecord.setLinkModuleName("time");
		toRecord.setLinkDocumentName("Timesheet");
		toRecord.setLinkBizId("ts12");
		toRecord.setFromUserId(bob.getId());
		toRecord.setFromName("Bob Contact");
		toRecord = commit(toRecord);
		Notification thread = notification(alice, Kind.message, "Message", minutesAgo(20), minutesAgo(5));
		thread.setLinkThreadId("thread-1");
		thread = commit(thread);
		Notification none = commit(notification(alice, Kind.system, "Notice", minutesAgo(30), null));

		Answer answer = new Request("GET", "/notifications").as(alice).send();

		assertEquals(200, answer.status);
		Map<String, Object> json = json(answer);
		assertEquals(Boolean.FALSE, json.get("more"));
		List<Map<String, Object>> items = items(answer);
		assertEquals(3, items.size());
		Map<String, Object> first = items.get(0);
		assertEquals(NOTIFICATION_KEYS, first.keySet().toString());
		assertEquals(toRecord.getBizId(), first.get("id"));
		assertEquals("mention", first.get("kind"));
		assertEquals("Mentioned", first.get("title"));
		assertEquals("in Timesheet 12", first.get("text"));
		assertEquals(Map.of("module", "time", "document", "Timesheet", "bizId", "ts12"), first.get("link"));
		assertEquals(Map.of("id", bob.getId(), "name", "Bob Contact"), first.get("from"));
		assertEquals(Instant.ofEpochMilli(created.getTime()).toString(), first.get("created"));
		assertNull(first.get("read"));
		Map<String, Object> second = items.get(1);
		assertEquals(thread.getBizId(), second.get("id"));
		assertEquals(Map.of("thread", "thread-1"), second.get("link"));
		assertTrue(((String) second.get("read")).endsWith("Z"), second.toString());
		Map<String, Object> third = items.get(2);
		assertEquals(none.getBizId(), third.get("id"));
		assertTrue(third.containsKey("link") && (third.get("link") == null), third.toString());
		assertTrue(third.containsKey("from") && (third.get("from") == null), third.toString());
		assertNull(third.get("text"));
	}

	/**
	 * Decision 63: 30 reminders due at 09:00 fire into 30 notifications created in the same second, more than a page.
	 * Paging from the last one shown, by its created time and bizId, reaches every one of them and the older one,
	 * each once, in order. (With "created at or before" the second page came back the same for ever.)
	 */
	@Test
	void pagesAreNewestFirstAndContinueAfterTheLastShownSoEqualTimesNeitherRepeatNorStall() throws Exception {
		Timestamp nine = new Timestamp(OffsetDateTime.now(ZoneOffset.UTC).minusDays(1).withHour(9).withMinute(0).withSecond(0).withNano(0)
														.toInstant().toEpochMilli());
		List<String> expected = new ArrayList<>();
		expected.add(commit(notification(alice, Kind.system, "newest", minutesAgo(1), null)).getBizId());
		Persistence p = CORE.getPersistence();
		for (int i = 0; i < 30; i++) {
			p.save(notification(alice, Kind.reminder, "Chase invoice " + i, nine, null));
		}
		p.commit(false);
		p.evictAllCached();
		p.begin();
		// equal times are in bizId order, descending, as the database collates bizIds
		List<String> tied = p.newBizQL("select bean.bizId from {admin.Notification} as bean " +
										"where bean.recipientUserId = :userId and bean.createdTime = :nine order by bean.bizId desc")
								.putParameter("userId", alice.getId())
								.putParameter("nine", nine)
								.scalarResults(String.class);
		assertEquals(30, tied.size());
		expected.addAll(tied);
		expected.add(commit(notification(alice, Kind.system, "oldest", new Timestamp(nine.getTime() - 1000L), null)).getBizId());

		// page as the panel does: from the created time and id of the last one shown
		List<String> shown = new ArrayList<>();
		String before = null;
		String beforeId = null;
		boolean more = true;
		int pages = 0;
		while (more) {
			Request request = new Request("GET", "/notifications").as(alice);
			if (before != null) {
				request.parameter("before", before).parameter("beforeId", beforeId);
			}
			Answer answer = request.send();
			List<Map<String, Object>> items = items(answer);
			assertTrue(items.size() <= 20, answer.body);
			for (Map<String, Object> item : items) {
				shown.add((String) item.get("id"));
				before = (String) item.get("created");
				beforeId = (String) item.get("id");
			}
			more = ((Boolean) json(answer).get("more")).booleanValue();
			assertTrue(++pages < 10, "paging stalled");
		}

		assertEquals(2, pages);
		assertEquals(expected, shown);
	}

	@Test
	void aPageAfterANotificationGivenByTimeAloneOrByIdAloneIsRefused() throws Exception {
		String time = iso(minutesAgo(5));
		assertBadRequest(new Request("GET", "/notifications").as(alice).parameter("before", time).send(), "The page asked for is not valid.");
		assertBadRequest(new Request("GET", "/notifications").as(alice).parameter("beforeId", "n1").send(), "The page asked for is not valid.");
		assertBadRequest(new Request("GET", "/notifications").as(alice).parameter("before", time).parameter("beforeId", "x".repeat(37)).send(),
							"The page asked for is not valid.");
		assertEquals(200, new Request("GET", "/notifications").as(alice).parameter("before", time).parameter("beforeId", "x".repeat(36)).send().status);
	}

	@Test
	void aPageAskedForWithABadBeforeOrLimitIsRefused() throws Exception {
		assertEquals(400, new Request("GET", "/notifications").as(alice).parameter("before", "yesterday").parameter("beforeId", "n1").send().status);
		assertEquals(400, new Request("GET", "/notifications").as(alice).parameter("limit", "many").send().status);
		assertEquals(400, new Request("GET", "/notifications").as(alice).parameter("limit", "0").send().status);
		Answer answer = new Request("GET", "/notifications").as(alice).parameter("limit", "1000").send();
		assertEquals(200, answer.status);
	}

	@Test
	void markingOneReadReadsItAndPushesActivityAfterTheCommit() throws Exception {
		Notification first = commit(notification(alice, Kind.system, "one", minutesAgo(2), null));
		commit(notification(alice, Kind.system, "two", minutesAgo(1), null));
		Receiver receiver = receiver(alice);

		Answer answer = new Request("POST", "/notifications/" + first.getBizId() + "/read").as(alice).json("{}").send();

		assertEquals(200, answer.status);
		assertEquals("{}", answer.body);
		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Map.of("type", "c", "what", "activity")), receiver.messages.get(0).getItems());
		assertEquals(List.of(Long.valueOf(1)), receiver.unreadSeenByAnotherTransaction, "the push came after the commit");
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
		Notification read = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, first.getBizId()));
		assertNotNull(read.getReadTime());
	}

	@Test
	void markingAllReadReadsOnlyTheUsersAndPushesActivity() throws Exception {
		commit(notification(alice, Kind.system, "one", minutesAgo(2), null));
		commit(notification(alice, Kind.system, "two", minutesAgo(1), null));
		commit(notification(bob, Kind.system, "Bob's", minutesAgo(1), null));
		Receiver receiver = receiver(alice);

		Answer answer = new Request("POST", "/notifications/read").as(alice).json("{}").send();

		assertEquals(200, answer.status);
		assertEquals(List.of(Long.valueOf(0)), receiver.unreadSeenByAnotherTransaction, "the push came after the commit");
		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(bob).send().body);
	}

	@Test
	void markingAnUnknownNotificationReadIsNotFoundAndPushesNothing() throws Exception {
		Receiver receiver = receiver(alice);

		assertNotFound(new Request("POST", "/notifications/" + UUID.randomUUID() + "/read").as(alice).json("{}").send());

		assertTrue(receiver.messages.isEmpty());
	}

	@Test
	void remindersAreCreatedListedDueFirstUpdatedAndDeleted() throws Exception {
		Receiver receiver = receiver(alice);
		String later = iso(minutesAgo(-120));
		String sooner = iso(minutesAgo(-60));

		Answer created = new Request("POST", "/reminders").as(alice)
				.json("{\"due\":\"" + later + "\",\"text\":\"  Chase the invoice  \",\"about\":{\"module\":\"admin\",\"document\":\"Contact\",\"bizId\":\"c1\",\"bizKey\":\"INV-2291\"}}")
				.send();
		Answer plain = new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + sooner + "\",\"text\":\"Call the bank\",\"about\":null}").send();

		assertEquals(200, created.status, created.body);
		Map<String, Object> reminder = json(created);
		assertEquals(REMINDER_KEYS, reminder.keySet().toString());
		assertEquals(later, reminder.get("due"));
		assertEquals("Chase the invoice", reminder.get("text"));
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "INV-2291"), reminder.get("about"));
		assertNull(reminder.get("fired"));
		assertEquals(200, plain.status, plain.body);
		assertNull(json(plain).get("about"));
		assertEquals(2, receiver.messages.size());

		List<Map<String, Object>> listed = items(new Request("GET", "/reminders").as(alice).send());
		assertEquals(List.of(json(plain).get("id"), reminder.get("id")), List.of(listed.get(0).get("id"), listed.get(1).get("id")));
		assertEquals(REMINDER_KEYS, listed.get(0).keySet().toString());

		String id = (String) reminder.get("id");
		String moved = iso(minutesAgo(-30));
		Answer updated = new Request("POST", "/reminders").as(alice)
				.json("{\"id\":\"" + id + "\",\"due\":\"" + moved + "\",\"text\":\"Chase it now\",\"about\":null}").send();
		assertEquals(200, updated.status, updated.body);
		assertEquals(id, json(updated).get("id"));
		assertEquals(moved, json(updated).get("due"));
		assertEquals("Chase it now", json(updated).get("text"));
		assertNull(json(updated).get("about"));
		assertEquals(2, items(new Request("GET", "/reminders").as(alice).send()).size());

		Answer deleted = new Request("POST", "/reminders/" + id + "/delete").as(alice).json("{}").send();
		assertEquals(200, deleted.status);
		assertEquals("{}", deleted.body);
		assertEquals(List.of(json(plain).get("id")), ids(items(new Request("GET", "/reminders").as(alice).send())));
		assertEquals(4, receiver.messages.size());
	}

	/**
	 * Plan decision 64: the reminders list leaves out a fired reminder, and updating one answers 404 as an unknown
	 * reminder does, so it cannot be re-armed to fire again; "Remind me again" makes a new one.
	 */
	@Test
	void theRemindersListLeavesOutFiredRemindersWhichCannotBeUpdated() throws Exception {
		Reminder fired = reminder(alice, "Fired", minutesAgo(10));
		fired.setFiredTime(minutesAgo(9));
		fired = commit(fired);
		Receiver receiver = receiver(alice);

		assertEquals(List.of(), items(new Request("GET", "/reminders").as(alice).send()));
		assertNotFound(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + fired.getBizId() + "\",\"due\":\"" + iso(minutesAgo(-30)) + "\",\"text\":\"Again\",\"about\":null}").send());

		assertEquals(List.of(), items(new Request("GET", "/reminders").as(alice).send()));
		Reminder stillFired = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, fired.getBizId()));
		assertNotNull(stillFired.getFiredTime());
		assertTrue(receiver.messages.isEmpty());
	}

	/**
	 * Plan decision 64: at the cap, re-arming a reminder that fired (its notification counts) cannot make room for
	 * another fire: the update is refused, and so is a new reminder.
	 */
	@Test
	void reArmingAFiredReminderAtTheCapIsRefusedSoTheCapHolds() throws Exception {
		Persistence p = CORE.getPersistence();
		for (int i = 0; i < Cockpit.MAX_UNFIRED_REMINDERS - 1; i++) {
			p.save(reminder(alice, "Reminder " + i, minutesAgo(-60)));
		}
		Reminder fired = reminder(alice, "Fired", minutesAgo(2));
		fired.setFiredTime(minutesAgo(1));
		p.save(fired);
		p.save(notification(alice, Kind.reminder, "Fired", minutesAgo(1), null));
		p.commit(false);
		p.evictAllCached();
		p.begin();
		String due = iso(minutesAgo(-1));
		String tooMany = "You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.";

		assertNotFound(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + fired.getBizId() + "\",\"due\":\"" + due + "\",\"text\":\"Again\"}").send());
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"Another\"}").send(), tooMany);
		assertEquals(Cockpit.MAX_UNFIRED_REMINDERS - 1, items(new Request("GET", "/reminders").as(alice).send()).size());
	}

	/**
	 * Plan decision 64: a due time that is not in the future is refused on create and on update, and a fired reminder
	 * stays fired.
	 */
	@Test
	void aDueTimeNotInTheFutureIsRefusedOnCreateAndUpdateAndAFiredReminderStaysFired() throws Exception {
		Reminder unfired = commit(reminder(alice, "Unfired", minutesAgo(-60)));
		Reminder fired = reminder(alice, "Fired", minutesAgo(10));
		fired.setFiredTime(minutesAgo(9));
		fired = commit(fired);
		Receiver receiver = receiver(alice);
		String past = iso(minutesAgo(1));
		String inTheFuture = "A reminder must be due in the future.";

		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + past + "\",\"text\":\"Past\"}").send(), inTheFuture);
		assertBadRequest(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + unfired.getBizId() + "\",\"due\":\"" + past + "\",\"text\":\"Moved back\"}").send(), inTheFuture);
		// a fired reminder cannot be updated at all
		assertNotFound(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + fired.getBizId() + "\",\"due\":\"" + past + "\",\"text\":\"Again now\"}").send());

		assertTrue(receiver.messages.isEmpty());
		List<Map<String, Object>> listed = items(new Request("GET", "/reminders").as(alice).send());
		assertEquals(List.of(unfired.getBizId()), ids(listed));
		assertEquals("Unfired", listed.get(0).get("text"));
		Reminder stillFired = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, fired.getBizId()));
		assertNotNull(stillFired.getFiredTime());
	}

	@Test
	void aReminderWithoutADueTimeOrTextOrWithABadBodyIsRefusedAndNothingChanges() throws Exception {
		Reminder existing = commit(reminder(alice, "Existing", minutesAgo(-60)));
		String due = iso(minutesAgo(-60));

		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"text\":\"No due\"}").send(), "A reminder needs a due time.");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"tomorrow\",\"text\":\"Bad due\"}").send(), "A reminder needs a due time.");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("{\"due\":\"" + due + "\",\"text\":\"  \"}").send(), "A reminder needs text.");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("[1,2]").send(), "The request is not valid.");
		assertBadRequest(new Request("POST", "/reminders").as(alice).json("not json").send(), "The request is not valid.");
		assertBadRequest(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":3,\"due\":\"" + due + "\",\"text\":\"Bad id\"}").send(), "The request is not valid.");
		assertBadRequest(new Request("POST", "/reminders").as(alice)
							.json("{\"id\":\"" + existing.getBizId() + "\",\"due\":\"" + due + "\",\"text\":\"Changed\",\"about\":{\"module\":\"admin\"}}").send(),
							"The request is not valid.");
		assertBadRequest(new Request("POST", "/reminders").as(alice)
							.json("{\"due\":\"" + due + "\",\"text\":\"Bad about\",\"about\":\"admin.Contact\"}").send(), "The request is not valid.");

		assertEquals(List.of(existing.getBizId()), ids(items(new Request("GET", "/reminders").as(alice).send())));
		assertEquals("Existing", items(new Request("GET", "/reminders").as(alice).send()).get(0).get("text"));
	}

	@Test
	void aPostBodyNamingAClassDoesNotLoadIt() throws Exception {
		Answer answer = new Request("POST", "/reminders").as(alice)
				.json("{\"class\":\"java.lang.Thread\",\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"Plain\",\"about\":null}").send();

		assertEquals(200, answer.status, answer.body);
		assertEquals("Plain", json(answer).get("text"));
	}

	@Test
	void remindMeAgainMakesANewReminderFromTheNotificationAndMarksItRead() throws Exception {
		Notification fired = notification(alice, Kind.reminder, "Chase the invoice", minutesAgo(5), null);
		fired.setText("INV-2291");
		fired.setLinkModuleName("admin");
		fired.setLinkDocumentName("Contact");
		fired.setLinkBizId("c1");
		fired = commit(fired);
		Receiver receiver = receiver(alice);
		String due = iso(minutesAgo(-60));

		Answer answer = new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice).json("{\"due\":\"" + due + "\"}").send();

		assertEquals(200, answer.status, answer.body);
		Map<String, Object> reminder = json(answer);
		assertEquals(REMINDER_KEYS, reminder.keySet().toString());
		assertEquals(due, reminder.get("due"));
		assertEquals("Chase the invoice", reminder.get("text"));
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "INV-2291"), reminder.get("about"));
		assertNull(reminder.get("fired"));
		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Long.valueOf(0)), receiver.unreadSeenByAnotherTransaction, "the push came after the commit");
		assertEquals(List.of(reminder.get("id")), ids(items(new Request("GET", "/reminders").as(alice).send())));

		// from a read notification, and a second time, is allowed
		Answer again = new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice).json("{\"due\":\"" + due + "\"}").send();
		assertEquals(200, again.status, again.body);
		assertEquals(2, items(new Request("GET", "/reminders").as(alice).send()).size());
	}

	@Test
	void remindMeAgainFromANotificationWithNoLinkIsAboutNothing() throws Exception {
		Notification fired = commit(notification(alice, Kind.reminder, "Call the bank", minutesAgo(5), null));

		Answer answer = new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\"}").send();

		assertEquals(200, answer.status, answer.body);
		Map<String, Object> reminder = json(answer);
		assertTrue(reminder.containsKey("about") && (reminder.get("about") == null), reminder.toString());
	}

	@Test
	void remindMeAgainIsRefusedForEveryCaseInDecision54() throws Exception {
		Notification fired = commit(notification(alice, Kind.reminder, "Fired", minutesAgo(5), null));
		Notification mention = commit(notification(alice, Kind.mention, "Mention", minutesAgo(5), null));
		Notification bobs = commit(notification(bob, Kind.reminder, "Bob's", minutesAgo(5), null));
		String future = "{\"due\":\"" + iso(minutesAgo(-60)) + "\"}";
		Receiver receiver = receiver(alice);

		assertBadRequest(new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"" + iso(minutesAgo(1)) + "\"}").send(), "A reminder must be due in the future.");
		assertBadRequest(new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice).json("{}").send(), "A reminder needs a due time.");
		assertBadRequest(new Request("POST", "/notifications/" + fired.getBizId() + "/remind").as(alice)
							.json("{\"due\":\"soon\"}").send(), "A reminder needs a due time.");
		assertBadRequest(new Request("POST", "/notifications/" + mention.getBizId() + "/remind").as(alice).json(future).send(),
							"Only a reminder can remind you again.");
		assertNotFound(new Request("POST", "/notifications/" + UUID.randomUUID() + "/remind").as(alice).json(future).send());
		assertNotFound(new Request("POST", "/notifications/" + bobs.getBizId() + "/remind").as(alice).json(future).send());

		assertTrue(receiver.messages.isEmpty());
		assertEquals(List.of(), items(new Request("GET", "/reminders").as(alice).send()));
		assertEquals("{\"activity\":2,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
	}

	@Test
	void aNotificationFromAUserInOneDataGroupToAUserInAnotherAppearsForTheRecipient() throws Exception {
		// Alice is in groupA and Bob in groupB; Alice's request sends Bob a notification
		AbstractPersistence.get().setUser(alice);
		EXT.getCockpit().notify(bob).title("From Alice").from(alice).send();
		AbstractPersistence.get().setUser(superUser);

		List<Map<String, Object>> items = items(new Request("GET", "/notifications").as(bob).send());

		assertEquals(1, items.size());
		assertEquals("From Alice", items.get(0).get("title"));
		assertEquals(Map.of("id", alice.getId(), "name", "alice Contact"), items.get(0).get("from"));
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(bob).send().body);
		assertEquals(List.of(), items(new Request("GET", "/notifications").as(alice).send()));
	}

	// ======== support ========

	/** A call, with the body a POST sends. */
	private record Call(String method, String path, String body) {
		// a value
	}

	/** Every call the servlet answers, with ids in the paths. */
	private static List<Call> everyCall(String notificationId, String reminderId) {
		String due = "{\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"t\",\"about\":null}";
		return List.of(new Call("GET", "/counts", null),
						new Call("GET", "/notifications", null),
						new Call("GET", "/reminders", null),
						new Call("POST", "/notifications/read", "{}"),
						new Call("POST", "/notifications/" + notificationId + "/read", "{}"),
						new Call("POST", "/notifications/" + notificationId + "/remind", due),
						new Call("POST", "/reminders", due),
						new Call("POST", "/reminders/" + reminderId + "/delete", "{}"));
	}

	private static void assertRefused(Answer answer, String message) {
		assertEquals(403, answer.status, message);
		assertEquals("{\"error\":\"You cannot use the cockpit.\"}", answer.body, message);
	}

	private static void assertNotFound(Answer answer) {
		assertEquals(404, answer.status, answer.body);
		assertTrue(Set.of("{\"error\":\"That notification no longer exists.\"}", "{\"error\":\"That reminder no longer exists.\"}")
						.contains(answer.body), answer.body);
	}

	private static void assertBadRequest(Answer answer, String error) {
		assertEquals(400, answer.status, answer.body);
		assertEquals("{\"error\":\"" + error + "\"}", answer.body);
	}

	private static Map<String, Object> json(Answer answer) throws Exception {
		return JSON.unmarshall(answer.body, Map.class);
	}

	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> items(Answer answer) throws Exception {
		assertEquals(200, answer.status, answer.body);
		return (List<Map<String, Object>>) json(answer).get("items");
	}

	private static List<Object> ids(List<Map<String, Object>> items) {
		List<Object> result = new ArrayList<>(items.size());
		for (Map<String, Object> item : items) {
			result.add(item.get("id"));
		}
		return result;
	}

	private static String iso(Timestamp time) {
		return Instant.ofEpochMilli(time.getTime()).toString();
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - TimeUnit.MINUTES.toMillis(minutes));
	}

	private static Notification notification(User recipient, Kind kind, String title, Timestamp created, Timestamp read) {
		Notification result = Notification.newInstance(recipient);
		result.setRecipientUserId(recipient.getId());
		result.setKind(kind);
		result.setTitle(title);
		result.setCreatedTime(created);
		result.setReadTime(read);
		return result;
	}

	private static Reminder reminder(User owner, String text, Timestamp due) {
		Reminder result = CockpitStaticSingleton.get().newReminder(owner);
		result.setText(text);
		result.setDueTime(due);
		return result;
	}

	/**
	 * Saves and commits a bean in the thread's persistence, so that the servlet's requests see it as committed.
	 */
	private static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	private static long count(String from, String userBinding, User user) {
		Number result = CORE.getPersistence().newBizQL("select count(bean) from " + from + " as bean where bean." + userBinding + " = :userId")
										.putParameter("userId", user.getId())
										.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * Makes a user of this name the customer's public user, committed so that the repository's own connection sees it.
	 */
	private static void makePublicUser(String userName) {
		UserExtension publicUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		publicUser.setUserName(userName);
		publicUser = CORE.getPersistence().save(publicUser);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		commit(configuration);
	}

	/**
	 * Saves and commits a security user with the user's id and name and a cockpit role, so that the servlet can
	 * establish them from their principal.
	 */
	private static void persist(UserImpl user) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setBizId(user.getId());
		result.setUserName(user.getName());
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		result.addRolesElement(role);
		commit(result);
	}

	/**
	 * Re-establishes the thread's persistence as the super user, after a request committed and removed it.
	 */
	private void reopen() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(superUser);
		persistence.begin();
	}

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
		return result;
	}

	private Receiver receiver(User user) {
		Receiver result = new Receiver(user.getId());
		PushMessage.RECEIVERS.add(result);
		return result;
	}

	/**
	 * A push receiver that records each message and, when it arrives, how many of its user's notifications are
	 * unread as another transaction sees them, which shows whether the push came after the commit.
	 */
	private final class Receiver implements PushMessageReceiver {
		private final String userId;
		private final List<PushMessage> messages = new ArrayList<>();
		private final List<Long> unreadSeenByAnotherTransaction = new ArrayList<>();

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
			// a connection of its own sees only what was committed
			try (SQLDataAccess sql = EXT.newSQLDataAccess()) {
				Number unread = sql.newSQL("select count(*) from ADM_Notification where recipientUserId = :userId and readTime is null")
										.putParameter("userId", userId, false)
										.scalarResult(Number.class);
				unreadSeenByAnotherTransaction.add(Long.valueOf((unread == null) ? 0L : unread.longValue()));
			}
			catch (Exception e) {
				throw new IllegalStateException(e);
			}
		}
	}

	/** A request body, as the container would give it: the bytes of its text in UTF-8. */
	private static final class Body extends jakarta.servlet.ServletInputStream {
		private final java.io.ByteArrayInputStream bytes;

		private Body(String text) {
			bytes = new java.io.ByteArrayInputStream(text.getBytes(java.nio.charset.StandardCharsets.UTF_8));
		}

		@Override
		public int read() {
			return bytes.read();
		}

		@Override
		public int read(byte[] buffer, int offset, int length) {
			return bytes.read(buffer, offset, length);
		}

		@Override
		public boolean isFinished() {
			return bytes.available() == 0;
		}

		@Override
		public boolean isReady() {
			return true;
		}

		@Override
		public void setReadListener(jakarta.servlet.ReadListener listener) {
			// reads never block
		}
	}

	/** What the servlet answered. */
	private static final class Answer {
		private int status = 200;
		private String contentType;
		private final Map<String, String> headers = new HashMap<>();
		private String body;
		/** The session's CSRF token, which the response should carry; null when the request had no session. */
		private String sessionToken;
		/** The mocked request, to verify what the servlet asked of it. */
		private HttpServletRequest request;
	}

	/**
	 * A request to the real servlet, from a mocked request whose session holds the user.
	 */
	private final class Request {
		private final String method;
		private final String path;
		private final Map<String, String> parameters = new HashMap<>();
		private User user;
		private boolean principal;
		/** Whether the principal has no name. */
		private boolean principalWithoutName;
		/** Whether the session holds otherUser rather than the request's user. */
		private boolean otherSessionUser;
		private User otherUser;
		private boolean registered = true;
		private boolean hasSession = true;
		private long contentLength = -1L;
		private String charset;
		/** The X-CSRF-TOKEN header to send: the session's token unless told otherwise. */
		private boolean sessionsToken = true;
		private String token;
		private String contentType;
		private String body;

		private Request(String method, String path) {
			this.method = method;
			this.path = path;
		}

		/** Signs the request in as the user, with a principal. */
		private Request as(User signedIn) {
			user = signedIn;
			principal = true;
			return this;
		}

		/** Signs the request in with a principal that has no name, the user in the session. */
		private Request asNoName(User sessionUser) {
			user = sessionUser;
			principal = true;
			principalWithoutName = true;
			return this;
		}

		/** Puts this user in the session, or none, whatever the principal is. */
		private Request sessionUser(User inSession) {
			otherSessionUser = true;
			otherUser = inSession;
			return this;
		}

		/** Puts the user in the session but sends no principal, as after a public page. */
		private Request session(User sessionUser) {
			user = sessionUser;
			principal = false;
			return this;
		}

		/** Leaves the session unregistered for the user, as after the user's password changed. */
		private Request unregistered() {
			registered = false;
			return this;
		}

		/** Sends the request with no session at all. */
		private Request noSession() {
			hasSession = false;
			return this;
		}

		/** Names this charset in the Content-Type. */
		private Request charset(String name) {
			charset = name;
			return this;
		}

		/** Sends this Content-Length header. */
		private Request contentLength(long length) {
			contentLength = length;
			return this;
		}

		/** Sends this X-CSRF-TOKEN header (null for none) instead of the session's token. */
		private Request token(String header) {
			sessionsToken = false;
			token = header;
			return this;
		}

		private Request parameter(String name, String value) {
			parameters.put(name, value);
			return this;
		}

		private Request json(String json) {
			contentType = JSON_TYPE;
			body = json;
			return this;
		}

		private Request body(String content) {
			body = content;
			if ((content != null) && (contentType == null)) {
				contentType = JSON_TYPE;
			}
			return this;
		}

		private Request contentType(String type) {
			contentType = type;
			return this;
		}

		@SuppressWarnings("resource") // the mocked request and response own their reader and writer
		Answer send() throws IOException {
			HttpSession session = mock(HttpSession.class);
			when(session.getId()).thenReturn("cockpit-session-" + UUID.randomUUID());
			Map<String, Object> attributes = new HashMap<>();
			User inSession = otherSessionUser ? otherUser : user;
			if (inSession != null) {
				attributes.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, inSession);
			}
			when(session.getAttribute(org.mockito.ArgumentMatchers.anyString())).thenAnswer(invocation -> attributes.get(invocation.getArgument(0)));
			doAnswer(invocation -> attributes.put(invocation.getArgument(0), invocation.getArgument(1)))
					.when(session).setAttribute(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.any());
			// the panel has the token from an earlier response
			String sessionToken = hasSession ? StateUtil.getSessionToken(session) : null;
			if (registered && (inSession != null)) {
				StateUtil.addSession(inSession.getId(), session);
			}

			HttpServletRequest request = mock(HttpServletRequest.class);
			when(request.getMethod()).thenReturn(method);
			when(request.getPathInfo()).thenReturn(path);
			when(request.getSession()).thenReturn(hasSession ? session : null);
			when(request.getSession(false)).thenReturn(hasSession ? session : null);
			// a request with none gets one when the servlet establishes the user from the principal
			when(request.getSession(true)).thenReturn(session);
			when(Long.valueOf(request.getContentLengthLong())).thenReturn(Long.valueOf(contentLength));
			when(request.getLocale()).thenReturn(java.util.Locale.ENGLISH);
			String principalName = (principal && (user != null)) ? user.getCustomerName() + '/' + user.getName() : null;
			when(request.getUserPrincipal()).thenReturn((principalName == null) ? null : (Principal) () -> (principalWithoutName ? null : principalName));
			when(request.getContentType()).thenReturn((charset == null) ? contentType : (contentType + "; charset=" + charset));
			when(request.getCharacterEncoding()).thenReturn(charset);
			when(request.getHeader("X-CSRF-TOKEN")).thenReturn(sessionsToken ? sessionToken : token);
			when(request.getInputStream()).thenReturn(new Body((body == null) ? "" : body));
			for (Map.Entry<String, String> parameter : parameters.entrySet()) {
				when(request.getParameter(parameter.getKey())).thenReturn(parameter.getValue());
			}

			Answer result = new Answer();
			result.sessionToken = sessionToken;
			result.request = request;
			StringWriter sink = new StringWriter();
			HttpServletResponse response = mock(HttpServletResponse.class);
			when(response.getWriter()).thenReturn(new PrintWriter(sink, true));
			doAnswer(invocation -> {
				result.status = invocation.<Integer>getArgument(0).intValue();
				return null;
			}).when(response).setStatus(anyInt());
			doAnswer(invocation -> {
				result.contentType = invocation.getArgument(0);
				return null;
			}).when(response).setContentType(org.mockito.ArgumentMatchers.anyString());
			doAnswer(invocation -> {
				result.headers.put(invocation.getArgument(0), invocation.getArgument(1));
				return null;
			}).when(response).setHeader(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString());
			doAnswer(invocation -> {
				result.headers.put(invocation.getArgument(0), invocation.getArgument(1));
				return null;
			}).when(response).addHeader(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString());

			try {
				new CockpitServlet().service(request, response);
			}
			finally {
				reopen();
			}
			result.body = sink.toString();
			return result;
		}
	}
}
