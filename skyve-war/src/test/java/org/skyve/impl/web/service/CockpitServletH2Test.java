package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.dataaccess.sql.SQLDataAccess;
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
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.CockpitStrings;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.servlet.http.HttpSession;
import util.AbstractCockpitServletH2Test;

/**
 * Tests {@link CockpitServlet} through the real servlet and the real cockpit service: who is refused, that one user
 * cannot reach another's notifications or reminders by any call, every call's JSON shape, paging with equal times,
 * "Remind me again" and its refusals, and the push after each change's commit.
 */
@SuppressWarnings({ "java:S5960", "java:S1192" }) // assertions and repeated JSON keys are test-only
class CockpitServletH2Test extends AbstractCockpitServletH2Test {
	private static final String NOTIFICATION_KEYS = "[id, kind, title, text, link, from, created, read]";
	private static final String REMINDER_KEYS = "[id, due, text, about, fired]";

	private UserImpl alice;
	private UserImpl bob;

	@BeforeEach
	void makeAliceAndBob() {
		alice = user("alice", "groupA", true);
		bob = user("bob", "groupB", true);
	}

	// ======== who is refused ========

	@Test
	void aRequestWithNoPrincipalIsRefusedForEveryCall() throws Exception {
		for (Call call : everyCall("n1", "r1")) {
			Answer answer = new Request(call.method(), call.path()).session(alice).body(call.body()).send();
			assertRefused(answer, call.toString());
		}
	}

	@Test
	void theCustomersPublicUserIsRefusedEvenWithAPrincipal() throws Exception {
		UserImpl publicUser = user("public." + System.nanoTime(), null, true);
		makePublicUser(publicUser.getName());

		for (Call call : everyCall("n1", "r1")) {
			assertRefused(new Request(call.method(), call.path()).as(publicUser).body(call.body()).send(), call.toString());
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
			assertRefused(new Request(call.method(), call.path()).as(carol).body(call.body()).send(), call.toString());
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
			assertRefused(new Request(call.method(), call.path()).as(alice).body(call.body()).send(), call.toString());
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
			if ("POST".equals(call.method())) {
				for (String header : new String[] {null, "wrong", ""}) {
					Answer answer = new Request(call.method(), call.path()).as(alice).json(call.body()).token(header).send();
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
			if ("GET".equals(call.method())) {
				Answer answer = new Request(call.method(), call.path()).as(alice).token(null).send();
				assertEquals(200, answer.status, call.toString());
			}
		}
	}

	@Test
	void everyResponseButTheStringsCarriesTheSessionsCsrfToken() throws Exception {
		List<Answer> answers = new ArrayList<>();
		for (Call call : everyCall("n1", "r1")) {
			answers.add(new Request(call.method(), call.path()).as(alice).body(call.body()).send());
			answers.add(new Request(call.method(), call.path()).session(alice).body(call.body()).send());
		}
		answers.add(new Request("PUT", "/counts").as(alice).send());
		answers.add(new Request("GET", "/nothing").as(alice).send());
		answers.add(new Request("POST", "/notifications/read").as(alice).body("{}").contentType("text/plain").send());

		for (Answer answer : answers) {
			assertNotNull(answer.sessionToken);
			assertEquals(answer.sessionToken, answer.headers.get("X-CSRF-TOKEN"), answer.status + " " + answer.body);
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"), answer.status + " " + answer.body);
		}
		Answer strings = new Request("GET", "/strings").as(alice).send();
		assertNotNull(strings.sessionToken);
		assertNull(strings.headers.get("X-CSRF-TOKEN"), strings.status + " " + strings.body);
	}

	/**
	 * The strings, at the URL that the page gives the panel, are for the browser to keep, so they carry no CSRF token:
	 * the panel sends back the token of the last answer that has one. In the user's language, all of them.
	 */
	@Test
	void theStringsAtTheirHashAreCachedAndCarryNoToken() throws Exception {
		alice.setLanguageTag("de");
		CockpitStrings german = CockpitStrings.get(Locale.GERMAN);

		Answer answer = new Request("GET", "/strings?v=" + german.getHash()).as(alice).send();

		assertEquals(200, answer.status, answer.body);
		assertEquals(JSON_TYPE, answer.contentType);
		assertEquals(Map.of("strings", german.getStrings()), json(answer));
		assertEquals("Cockpit schlie\u00DFen", ((Map<?, ?>) json(answer).get("strings")).get("cockpit.close"));
		assertEquals("private, max-age=31536000, immutable", answer.headers.get("Cache-control"));
		assertNull(answer.headers.get("X-CSRF-TOKEN"));
	}

	/**
	 * Without the hash of the strings (none, a page's from before a redeploy, another language's) the answer is the
	 * user's strings as they are now, not cached, and with no token either.
	 */
	@Test
	void theStringsAtAnythingElseAreTheCurrentOnesAndNotCached() throws Exception {
		CockpitStrings english = CockpitStrings.get(Locale.ENGLISH);

		for (String path : List.of("/strings", "/strings?v=", "/strings?v=0123456789abcdef", "/strings?v=" + CockpitStrings.get(Locale.GERMAN).getHash())) {
			Answer answer = new Request("GET", path).as(alice).send();

			assertEquals(200, answer.status, path + " " + answer.body);
			assertEquals(Map.of("strings", english.getStrings()), json(answer), path);
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"), path);
			assertNull(answer.headers.get("X-CSRF-TOKEN"), path);
		}
	}

	/**
	 * Whoever is refused every other call is refused the strings as well, at their hash too, and no refusal, failure or
	 * other call under {@code strings} is cached.
	 */
	@Test
	void theStringsAreRefusedAsAnyCallIsAndARefusalIsNotCached() throws Exception {
		String path = "/strings?v=" + CockpitStrings.get(Locale.ENGLISH).getHash();
		UserImpl carol = user("carol", null, false);
		UserImpl publicUser = user("public." + System.nanoTime(), null, true);
		makePublicUser(publicUser.getName());

		Answer noPrincipal = new Request("GET", path).session(alice).send();
		Answer noRole = new Request("GET", path).as(carol).send();
		Answer thePublicUser = new Request("GET", path).as(publicUser).send();
		Answer unregistered = new Request("GET", path).as(alice).unregistered().send();
		Answer head = new Request("HEAD", path).as(alice).send();
		Answer post = new Request("POST", path).as(alice).json("{}").send();
		Answer under = new Request("GET", "/strings/more").as(alice).send();

		assertRefused(noPrincipal, "no principal");
		assertRefused(noRole, "no cockpit role");
		assertRefused(thePublicUser, "the public user");
		assertRefused(unregistered, "an unregistered session");
		assertEquals(405, head.status);
		assertEquals(404, post.status);
		assertEquals(404, under.status);
		for (Answer answer : List.of(noPrincipal, noRole, thePublicUser, unregistered, head, post, under)) {
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"), answer.status + " " + answer.body);
			assertEquals(answer.sessionToken, answer.headers.get("X-CSRF-TOKEN"), answer.status + " " + answer.body);
		}
	}

	/**
	 * The response that starts a session sets its cookie, so it is not cached, whether the servlet made the session from
	 * the principal or a filter before it did.
	 */
	@Test
	void theStringsThatStartASessionAreNotCachedAndCarryNoToken() throws Exception {
		persist(alice);
		CockpitStrings english = CockpitStrings.get(Locale.ENGLISH);
		String path = "/strings?v=" + english.getHash();

		Answer noSession = new Request("GET", path).as(alice).noSession().send();
		Answer newSession = new Request("GET", path).as(alice).newSession().send();

		verify(noSession.request).getSession(true);
		for (Answer answer : List.of(noSession, newSession)) {
			assertEquals(200, answer.status, answer.body);
			assertEquals(Map.of("strings", english.getStrings()), json(answer));
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"));
			assertNull(answer.headers.get("X-CSRF-TOKEN"));
		}
	}

	/**
	 * A strings request that fails, or whose transaction something made rollback-only, answers as any call's failure
	 * does: 500, not cached, with the token.
	 */
	@Test
	void theStringsThatFailOrAreRolledBackAreNotCachedAndCarryTheToken() throws Exception {
		String path = "/strings?v=" + CockpitStrings.get(Locale.ENGLISH).getHash();
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository failing = spy(original);
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);
		ProvidedRepository rollingBack = spy(original);
		doAnswer(invocation -> {
			AbstractPersistence.get().setRollbackOnly();
			return null;
		}).when(rollingBack).retrievePublicUserName(CUSTOMER);
		List<Answer> answers = new ArrayList<>();
		try {
			for (ProvidedRepository repository : List.of(failing, rollingBack)) {
				ProvidedRepositoryFactory.set(repository);
				answers.add(new Request("GET", path).as(alice).send());
			}
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		for (Answer answer : answers) {
			assertEquals(500, answer.status, answer.body);
			assertNotNull(answer.sessionToken);
			assertEquals(answer.sessionToken, answer.headers.get("X-CSRF-TOKEN"));
			assertEquals("private,no-cache,no-store", answer.headers.get("Cache-control"));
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
	 * A call whose answer links to no record or list, as these do, asks for no UX/UI selection, nor for the user agent it
	 * would be chosen from (docs/theme-resolution.md): the panel polls some of them.
	 */
	@Test
	void aCallThatAnswersNoLinkDoesNotConsultTheUxUiSelection() throws Exception {
		Notification notification = commit(notification(alice, Kind.reminder, "Fired", minutesAgo(5), null));
		Reminder reminder = commit(reminder(alice, "Kept", minutesAgo(-60)));
		for (Call call : everyCall(notification.getBizId(), reminder.getBizId())) {
			Answer answer = new Request(call.method(), call.path()).as(alice).body(call.body()).send();
			assertTrue(answer.status < 300, call + " " + answer.body);
			verify(answer.request, never()).getHeader("User-Agent");
			verify(answer.request, never()).getAttribute(UserAgent.class.getName() + ".selection");
		}
	}

	// ======== where the user can open a record ========

	/**
	 * The records that notifications and reminders link to say where the user can open them: a basic user's menu has
	 * tags in the desktop alone, and no configuration.
	 */
	@Test
	void theRecordOfANotificationOrAReminderSaysWhereTheUserCanOpenIt() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		for (String document : new String[] {"Tag", "Configuration"}) {
			Notification notification = notification(alice, Kind.reminder, document, minutesAgo(5), null);
			notification.setLinkModuleName("admin");
			notification.setLinkDocumentName(document);
			notification.setLinkBizId("x1");
			commit(notification);
			Reminder reminder = reminder(alice, document, minutesAgo(-60));
			reminder.setAboutModuleName("admin");
			reminder.setAboutDocumentName(document);
			reminder.setAboutBizId("x1");
			commit(reminder);
		}

		Map<String, String> expected = Map.of("Tag", "elsewhere", "Configuration", "nowhere");
		assertEquals(expected, access(new Request("GET", "/notifications").as(alice).uxui("external").send(), "link"));
		assertEquals(expected, access(new Request("GET", "/reminders").as(alice).uxui("external").send(), "about"));
		expected = Map.of("Tag", "here", "Configuration", "nowhere");
		assertEquals(expected, access(new Request("GET", "/notifications").as(alice).uxui("desktop").send(), "link"));
		assertEquals(expected, access(new Request("GET", "/reminders").as(alice).uxui("desktop").send(), "about"));
	}

	/**
	 * A record stored by a module that only references its document is sent by the module that owns the document, which
	 * is the one that opens it and that its access is of; what is stored stays.
	 */
	@Test
	void aRecordStoredByAReferencingModuleIsSentByTheModuleThatOwnsItsDocument() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		Notification notification = notification(alice, Kind.reminder, "Tag", minutesAgo(5), null);
		notification.setLinkModuleName("kitchensink");
		notification.setLinkDocumentName("Tag");
		notification.setLinkBizId("t1");
		String notificationId = commit(notification).getBizId();
		Reminder reminder = reminder(alice, "Tag", minutesAgo(-60));
		reminder.setAboutModuleName("kitchensink");
		reminder.setAboutDocumentName("Tag");
		reminder.setAboutBizId("t1");
		reminder.setAboutBizKey("K");
		commit(reminder);

		reference("Tag", () -> {
			for (String[] expected : new String[][] {{"external", "elsewhere"}, {"desktop", "here"}}) {
				assertEquals(Map.of("module", "admin", "document", "Tag", "bizId", "t1", "access", expected[1]),
								items(new Request("GET", "/notifications").as(alice).uxui(expected[0]).send()).get(0).get("link"));
				assertEquals(Map.of("module", "admin", "document", "Tag", "bizId", "t1", "bizKey", "K", "access", expected[1]),
								items(new Request("GET", "/reminders").as(alice).uxui(expected[0]).send()).get(0).get("about"));
			}
		});
		assertEquals("kitchensink", CORE.getPersistence().newSQL("select linkModuleName from ADM_Notification where bizId = :id")
											.putParameter("id", notificationId, false).scalarResult(String.class));
	}

	/**
	 * A record that the user can open nowhere is sent as it is stored, saying nothing of which module owns its document.
	 */
	@Test
	void aRecordTheUserCanOpenNowhereIsSentByTheModuleItWasStoredBy() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		Notification notification = notification(alice, Kind.reminder, "Configuration", minutesAgo(5), null);
		notification.setLinkModuleName("kitchensink");
		notification.setLinkDocumentName("Configuration");
		notification.setLinkBizId("c1");
		commit(notification);

		reference("Configuration", () -> assertEquals(Map.of("module", "kitchensink", "document", "Configuration", "bizId", "c1", "access", "nowhere"),
														items(new Request("GET", "/notifications").as(alice).uxui("desktop").send()).get(0).get("link")));
	}

	/**
	 * A saved reminder is answered as the list answers it.
	 */
	@Test
	void aSavedRemindersRecordSaysWhereTheUserCanOpenIt() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");

		Answer answer = new Request("POST", "/reminders").as(alice).uxui("external")
				.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"t\",\"about\":{\"module\":\"admin\",\"document\":\"Tag\",\"bizId\":\"t1\",\"bizKey\":\"K\"}}")
				.send();

		assertEquals(200, answer.status, answer.body);
		assertEquals(Map.of("module", "admin", "document", "Tag", "bizId", "t1", "bizKey", "K", "access", "elsewhere"), json(answer).get("about"));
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
		UtilImpl.ACCESS_CONTROL = false;
		Answer answer = new Request("POST", "/reminders").as(alice)
				.json("{\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"Plain\",\"about\":{\"class\":\"java.lang.Thread\"," +
						"\"module\":\"admin\",\"document\":\"Contact\",\"bizId\":\"c1\",\"bizKey\":\"K\"}}").send();

		assertEquals(200, answer.status, answer.body);
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "K", "access", "here"), json(answer).get("about"));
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
		assertEquals(Map.of("module", "time", "document", "Timesheet", "bizId", "ts12", "access", "nowhere"), first.get("link"), "the customer has no module time");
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
		assertEquals(List.of(Long.valueOf(1)), receiver.seenByAnotherTransaction, "the push came after the commit");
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
		assertEquals(List.of(Long.valueOf(0)), receiver.seenByAnotherTransaction, "the push came after the commit");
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
		UtilImpl.ACCESS_CONTROL = false;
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
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "INV-2291", "access", "here"), reminder.get("about"));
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
		UtilImpl.ACCESS_CONTROL = false;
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
		assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", "c1", "bizKey", "INV-2291", "access", "here"), reminder.get("about"));
		assertNull(reminder.get("fired"));
		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Long.valueOf(0)), receiver.seenByAnotherTransaction, "the push came after the commit");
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
		// the fired reminder: a mention is counted with its thread, not in activity (plan_c2 Open questions 10, (a))
		assertEquals("{\"activity\":1,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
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

	private static Map<String, String> access(Answer answer, String key) throws Exception {
		Map<String, String> result = new HashMap<>();
		for (Map<String, Object> item : items(answer)) {
			Map<?, ?> linked = (Map<?, ?>) item.get(key);
			result.put((String) linked.get("document"), (String) linked.get("access"));
		}
		return result;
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

	private static long count(String from, String userBinding, User user) {
		Number result = CORE.getPersistence().newBizQL("select count(bean) from " + from + " as bean where bean." + userBinding + " = :userId")
										.putParameter("userId", user.getId())
										.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}
}
