package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.admin.domain.Tag;
import modules.admin.domain.UserRole;
import util.AbstractCockpitServletH2Test;

/**
 * Tests the messages' calls through the real {@link CockpitServlet} over H2, as the panel makes them: who is refused
 * (no principal, no session, the public user, a user without a cockpit role, a customer without cockpit roles); the
 * CSRF check of every {@code POST}; that no {@code GET} changes anything; that a thread another user, another
 * customer or someone who cannot read its record asks for answers the same 404; the bodies refused; the JSON of the
 * answers; that a deleted message's text is in no answer; the counts; the pushes, sent after the commit and never for a
 * refusal or a failure; a unique constraint race answered 409; and the public user's place in the directory, mentions
 * and notifications.
 */
@SuppressWarnings({"java:S5960", "java:S1192"}) // assertions and repeated JSON keys are test-only
class CockpitMessagesServletH2Test extends AbstractCockpitServletH2Test {
	private static final String NO_SUCH_THREAD = "{\"error\":\"That conversation was not found.\"}";
	private static final String BAD_REQUEST = "{\"error\":\"The request is not valid.\"}";
	/** What another connection counts when a push arrives: the messages the push's user can see in their threads. */
	private static final String MESSAGES_SEEN = "select count(*) from ADM_Message m where exists (select 1 from ADM_MessageThreadMember t " +
												"where t.threadId = m.threadId and t.userId = :userId)";

	private UserImpl alice;
	private UserImpl bobby;
	private UserImpl carol;

	@BeforeEach
	void makePeople() {
		alice = signedIn("alice");
		bobby = signedIn("bobby");
		carol = signedIn("carol");
	}

	// ======== who is refused ========

	@Test
	void everyMessagesCallRefusesAnyoneWhoCannotUseTheCockpit() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}"));
		UserImpl publicUser = signedIn("publi" + System.nanoTime());
		makeThePublicUser(publicUser);
		UserImpl noRole = user("norol", null, false);

		for (Call call : everyMessageCall(threadId, UUID.randomUUID().toString())) {
			assertRefused(new Request(call.method(), call.path()).session(alice).body(call.body()).send(), "no principal: " + call);
			assertRefused(new Request(call.method(), call.path()).as(publicUser).body(call.body()).send(), "the public user: " + call);
			assertRefused(new Request(call.method(), call.path()).as(noRole).body(call.body()).send(), "no cockpit role: " + call);
			if ("GET".equals(call.method())) {
				assertRefused(new Request(call.method(), call.path()).noSession().send(), "anonymous: " + call);
			}
		}
		cockpitRoles.remove(COCKPIT_ROLE);
		for (Call call : everyMessageCall(threadId, UUID.randomUUID().toString())) {
			assertRefused(new Request(call.method(), call.path()).as(alice).body(call.body()).send(), "no cockpit roles: " + call);
		}
	}

	@Test
	void everyMessagesPostWithoutTheSessionsCsrfTokenIsRefusedAndChangesNothing() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));
		String messageId = messageId(post(alice, "/messages", message(threadId, "Kept")));
		long before = count("select count(*) from ADM_Message") + count("select count(*) from ADM_MessageThread") +
						count("select count(*) from ADM_MessageThreadMember");
		Receiver receiver = receiver(bobby);

		for (Call call : everyMessageCall(threadId, messageId)) {
			if ("POST".equals(call.method())) {
				for (String header : new String[] {null, "wrong", ""}) {
					Answer answer = new Request(call.method(), call.path()).as(alice).json(call.body()).token(header).send();
					assertEquals(403, answer.status, call + " with " + header);
					assertEquals("{\"error\":\"The page is out of date. Reload it and try again.\"}", answer.body, call.toString());
				}
			}
		}

		assertAll(() -> assertEquals(before, count("select count(*) from ADM_Message") + count("select count(*) from ADM_MessageThread") +
												count("select count(*) from ADM_MessageThreadMember")),
					() -> assertEquals(1L, count("select count(*) from ADM_Message where text = 'Kept'"), "the message is as it was"),
					() -> assertTrue(receiver.messages.isEmpty()));
	}

	/**
	 * No {@code GET} changes anything a user sees or did: rows, read marks, counters and preferences. The one exception
	 * is a record thread's derived record state, which the plan re-evaluates at every open: see
	 * {@link #aGetOfARecordThreadRefreshesOnlyItsRecordsState()}.
	 */
	@Test
	void noGetChangesAnything() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));
		String messageId = messageId(post(alice, "/messages", message(threadId, "Hello")));
		String state = state();
		Receiver receiver = receiver(bobby);

		for (Call call : everyMessageCall(threadId, messageId)) {
			if ("GET".equals(call.method())) {
				Answer answer = new Request(call.method(), call.path()).as(bobby).token(null).send();
				assertTrue(answer.status < 500, call + " " + answer.body);
			}
		}

		assertEquals(state, state(), "the same rows, read marks and counters");
		assertTrue(receiver.messages.isEmpty());
	}

	/**
	 * A {@code GET} of a record thread refreshes the thread's stored record state, {@code aboutBizKey} and
	 * {@code aboutDeleted} (plan "Record threads": re-evaluated at every open), and nothing else.
	 */
	@Test
	void aGetOfARecordThreadRefreshesOnlyItsRecordsState() throws Exception {
		Contact contact = contact("Acme");
		String threadId = threadId(post(alice, "/messages", "{\"thread\":null,\"about\":" + about(contact) + ",\"text\":\"Hi\",\"mentions\":[],\"link\":null}"));
		Contact renamed = Objects.requireNonNull(CORE.getPersistence().retrieve(AdminDocument.CONTACT, contact.getBizId()));
		renamed.setName("Acme Renamed");
		commit(renamed);
		String before = state();
		String keyBefore = aboutBizKey(threadId);

		for (String path : new String[] {"/threads/" + threadId, "/threads/" + threadId + "/messages", "/threads/" + threadId + "/members",
											"/users?q=a&thread=" + threadId, "/threads"}) {
			assertEquals(200, new Request("GET", path).as(alice).send().status, path);
		}

		String keyAfter = aboutBizKey(threadId);
		assertAll(() -> assertTrue(keyAfter.contains("Acme Renamed"), keyAfter),
					() -> assertFalse(keyBefore.contains("Acme Renamed"), keyBefore),
					() -> assertEquals(before.replace(keyBefore, keyAfter), state(), "only the derived record state changed"));
	}

	/**
	 * A thread's record, and the record a message links to, say where the user can open them, in every answer that holds
	 * a thread or a message: a basic user's menu has tags in the desktop alone.
	 */
	@Test
	void aThreadsAndAMessagesRecordSayWhereTheUserCanOpenThem() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		Tag tag = tag(alice);
		String body = "{\"thread\":null,\"about\":" + about(tag) + ",\"text\":\"Hi\",\"mentions\":[],\"link\":" + about(tag) + "}";

		Map<String, Object> posted = json(new Request("POST", "/messages").as(alice).uxui("external").json(body).send());
		Map<?, ?> thread = (Map<?, ?>) posted.get("thread");
		Map<?, ?> message = (Map<?, ?>) posted.get("message");
		assertEquals("elsewhere", accessOf(thread));
		assertEquals("elsewhere", accessOf(message));
		String path = "/threads/" + thread.get("id");
		for (String[] expected : new String[][] {{"external", "elsewhere"}, {"desktop", "here"}}) {
			String uxui = expected[0];
			String access = expected[1];
			assertAll(() -> assertEquals(access, accessOf(items(new Request("GET", "/threads").as(alice).uxui(uxui).send()).get(0)), "threads"),
						() -> assertEquals(access, accessOf(json(new Request("GET", path).as(alice).uxui(uxui).send())), "thread"),
						() -> assertEquals(access, accessOf((Map<?, ?>) json(new Request("GET", "/threads/record?module=admin&document=Tag&bizId=" + tag.getBizId())
																				.as(alice).uxui(uxui).send()).get("thread")), "a record's thread"),
						() -> assertEquals(access, accessOf(items(new Request("GET", path + "/messages").as(alice).uxui(uxui).send()).get(0)), "messages"),
						() -> assertEquals(access, accessOf(json(new Request("POST", "/messages/" + message.get("id") + "/edit").as(alice).uxui(uxui)
																	.json("{\"text\":\"Again\"}").send())), "an edited message"));
		}
	}

	// ======== the same 404 for everyone who may not see a thread ========

	@Test
	void aThreadAnotherUserOrCustomerOrANonReaderAsksForIsTheSame404AsNone() throws Exception {
		String direct = threadId(post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}"));
		Tag tag = tag(alice);
		String recordThreadId = threadId(post(alice, "/messages", "{\"thread\":null,\"about\":" + about(tag) + ",\"text\":\"Mine\",\"mentions\":[],\"link\":null}"));
		String elsewhere = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Moved\",\"members\":[\"" + carol.getId() + "\"]}"));
		sql("update ADM_MessageThread set bizCustomer = 'test2' where bizId = '" + elsewhere + "'");
		sql("update ADM_MessageThreadMember set bizCustomer = 'test2' where threadId = '" + elsewhere + "'");
		String unknown = UUID.randomUUID().toString();

		try {
			List<Answer> answers = new ArrayList<>();
			for (String[] asked : new String[][] {{direct, "carol"}, {recordThreadId, "bobby"}, {elsewhere, "carol"}, {unknown, "carol"}}) {
				UserImpl user = "carol".equals(asked[1]) ? carol : bobby;
				for (String path : new String[] {"/threads/" + asked[0], "/threads/" + asked[0] + "/messages", "/threads/" + asked[0] + "/members",
													"/users?q=a&thread=" + asked[0]}) {
					answers.add(new Request("GET", path).as(user).send());
				}
				for (String path : new String[] {"/threads/" + asked[0] + "/read", "/threads/" + asked[0] + "/join"}) {
					answers.add(new Request("POST", path).as(user).json("{}").send());
				}
				answers.add(new Request("POST", "/messages").as(user).json(message(asked[0], "Let me in")).send());
			}
			answers.add(new Request("GET", "/threads/" + "x".repeat(37)).as(carol).send());

			for (Answer answer : answers) {
				assertEquals(404, answer.status, answer.body);
				assertEquals(NO_SUCH_THREAD, answer.body);
			}
			assertEquals(1L, count("select count(*) from ADM_Message"), "nothing was posted");
		}
		finally {
			sql("delete from ADM_MessageThreadMember where threadId = '" + elsewhere + "'");
			sql("delete from ADM_MessageThread where bizId = '" + elsewhere + "'");
		}
	}

	// ======== bodies and paths ========

	@Test
	void aBodyThatIsNotOfTheCallsShapeIsRefused() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[]}"));
		String longId = "x".repeat(37);

		String[][] refused = {
			{"/threads", "[]"},
			{"/threads", "{\"kind\":\"group\"}"},
			{"/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":\"" + bobby.getId() + "\"}"},
			{"/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + longId + "\"]}"},
			{"/threads", "{\"kind\":\"direct\"}"},
			{"/messages", "[]"},
			{"/messages", "{\"thread\":7,\"text\":\"Hi\"}"},
			{"/messages", "{\"thread\":\"" + threadId + "\",\"text\":\"Hi\",\"mentions\":\"everyone\"}"},
			{"/messages", "{\"thread\":\"" + threadId + "\",\"text\":\"Hi\",\"mentions\":[1]}"},
			{"/messages", "{\"thread\":null,\"about\":{\"module\":\"admin\"},\"text\":\"Hi\"}"},
			{"/messages", "{\"thread\":\"" + threadId + "\",\"text\":\"Hi\",\"link\":\"this\"}"},
			{"/threads/" + threadId + "/settings", "{\"muted\":\"yes\"}"},
			{"/threads/" + threadId + "/settings", "[]"},
			{"/threads/" + threadId + "/members", "{\"add\":\"" + bobby.getId() + "\"}"},
			{"/threads/" + threadId + "/members", "[]"},
			{"/threads/" + threadId + "/owner", "{}"},
			{"/preferences", "{\"digest\":\"no\"}"}};
		for (String[] call : refused) {
			Answer answer = new Request("POST", call[0]).as(alice).json(call[1]).send();
			assertEquals(400, answer.status, call[0] + ' ' + call[1] + ": " + answer.body);
			assertEquals(BAD_REQUEST, answer.body, call[0] + ' ' + call[1]);
		}

		assertAll(() -> assertEquals("{\"error\":\"Write something before you send.\"}",
										new Request("POST", "/messages").as(alice).json("{\"thread\":\"" + threadId + "\"}").send().body),
					() -> assertEquals(BAD_REQUEST, new Request("GET", "/threads/record?module=admin&document=Contact").as(alice).send().body),
					() -> assertEquals(BAD_REQUEST, new Request("GET", "/users?q=a&module=admin").as(alice).send().body),
					() -> assertEquals("{\"error\":\"The page asked for is not valid.\"}", new Request("GET", "/threads?limit=0").as(alice).send().body),
					() -> assertEquals("{\"error\":\"The page asked for is not valid.\"}",
										new Request("GET", "/threads/" + threadId + "/messages?before=soon&beforeId=m1").as(alice).send().body),
					() -> assertEquals("{\"error\":\"That message was not found.\"}",
										new Request("POST", "/messages/" + longId + "/edit").as(alice).json("{\"text\":\"x\"}").send().body),
					() -> assertEquals(404, new Request("GET", "/threads/" + threadId + "/nothing").as(alice).send().status),
					() -> assertEquals(404, new Request("POST", "/threads/" + threadId + "/nothing").as(alice).json("{}").send().status),
					() -> assertEquals(404, new Request("POST", "/messages/m1/nothing").as(alice).json("{}").send().status),
					() -> assertEquals(405, new Request("DELETE", "/threads/" + threadId).as(alice).send().status));
	}

	@Test
	void theRemainingRoutesAnswer() throws Exception {
		String channelId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));
		String longId = "x".repeat(37);

		assertAll(() -> assertEquals("{}", post(bobby, "/threads/" + channelId + "/leave", "{}").body),
					() -> assertEquals(NO_SUCH_THREAD, new Request("GET", "/threads/" + channelId).as(bobby).send().body, "left"),
					() -> assertEquals(NO_SUCH_THREAD, new Request("GET", "/threads/" + longId + "/messages").as(alice).send().body),
					() -> assertEquals(NO_SUCH_THREAD, new Request("GET", "/users?q=a&thread=" + longId).as(alice).send().body),
					() -> assertEquals("{\"error\":\"There is no such cockpit call.\"}", post(alice, "/users", "{}").body));
	}

	@Test
	void anIdOfOtherCharactersIsRefused() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[]}"));

		assertAll(() -> assertEquals(NO_SUCH_THREAD, new Request("GET", "/threads/a\nb").as(alice).send().body),
					() -> assertEquals(NO_SUCH_THREAD, new Request("GET", "/threads/a.b/messages").as(alice).send().body),
					() -> assertEquals(BAD_REQUEST, post(alice, "/messages", "{\"thread\":\"" + threadId + "\",\"text\":\"Hi\",\"mentions\":[\"a\\nb\"]}").body),
					() -> assertEquals(BAD_REQUEST, post(alice, "/threads/" + threadId + "/owner", "{\"user\":\"a b\"}").body),
					() -> assertEquals(200, post(alice, "/messages", "{\"thread\":\"" + threadId + "\",\"text\":\"Hi\",\"mentions\":[\"Ab-9_z\"]}").status));
	}

	/**
	 * A call that answers while its transaction has become rollback-only (a failure caught on the way) answers 500
	 * and pushes nothing, as Skyve's commit would roll it back and return as if it had committed.
	 */
	@Test
	void aRollbackOnlyTransactionAnswers500AndPushesNothing() throws Exception {
		InternalCockpit failing = mock(InternalCockpit.class);
		when(Integer.valueOf(failing.markAllNotificationsRead(any()))).thenAnswer(invocation -> {
			CORE.getPersistence().setRollbackOnly();
			return Integer.valueOf(0);
		});
		CockpitStaticSingleton.set(failing);
		Receiver receiver = receiver(alice);

		Answer answer = post(alice, "/notifications/read", "{}");

		assertEquals(500, answer.status, answer.body);
		assertTrue(answer.body.startsWith("{\"error\":\"An error occurred while processing your request. Reference: "), answer.body);
		assertTrue(receiver.messages.isEmpty());
	}

	// ======== shapes, counts and pushes ========

	@Test
	void aDirectMessageIsCountedOnceAndMarkAllReadLeavesIt() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}"));
		Receiver receiver = receiver(bobby, MESSAGES_SEEN);

		Answer posted = post(alice, "/messages", message(threadId, "Hello"));

		assertAll(() -> assertEquals("[message, thread, dropped]", json(posted).keySet().toString()),
					() -> assertEquals(List.of(Map.of("type", "c", "what", "messages", "thread", threadId)), receiver.messages.get(0).getItems()),
					() -> assertEquals(List.of(Map.of("type", "c", "what", "activity")), receiver.messages.get(1).getItems()),
					() -> assertEquals(List.of(Long.valueOf(1), Long.valueOf(1)), receiver.seenByAnotherTransaction, "each push came after the commit"),
					() -> assertEquals("{\"activity\":0,\"messages\":1,\"inbox\":0}", new Request("GET", "/counts").as(bobby).send().body));

		new Request("POST", "/notifications/read").as(bobby).json("{}").send();

		assertAll(() -> assertEquals("{\"activity\":0,\"messages\":1,\"inbox\":0}", new Request("GET", "/counts").as(bobby).send().body),
					() -> assertEquals(1L, count("select count(*) from ADM_Notification where readTime is null and recipientUserId = '" + bobby.getId() + "'"),
										"the message's notification is read with its thread"),
					() -> assertEquals(1, items(new Request("GET", "/notifications").as(bobby).send()).size(), "the Activity list still shows it"));

		new Request("POST", "/threads/" + threadId + "/read").as(bobby).json("{}").send();

		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(bobby).send().body);
	}

	@Test
	void theAnswersAreInThePlansShapes() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));
		post(alice, "/messages", message(threadId, "Hello"));

		Map<String, Object> threads = json(new Request("GET", "/threads").as(bobby).send());
		Map<String, Object> messages = json(new Request("GET", "/threads/" + threadId + "/messages").as(bobby).send());
		Map<String, Object> members = json(new Request("GET", "/threads/" + threadId + "/members").as(bobby).send());
		Map<String, Object> users = json(new Request("GET", "/users?q=car&thread=" + threadId).as(alice).send());
		Map<String, Object> preferences = json(new Request("GET", "/preferences").as(bobby).send());

		assertAll(() -> assertEquals("[items, more]", threads.keySet().toString()),
					() -> assertEquals("[id, kind, name, members, member, owner, unread, muted, notifyAll, last, about]",
										((Map<?, ?>) ((List<?>) threads.get("items")).get(0)).keySet().toString()),
					() -> assertEquals("[items, more, readUpTo]", messages.keySet().toString()),
					() -> assertEquals("[id, thread, author, text, mentions, about, created, edited, deleted, editableUntil, links]",
										((Map<?, ?>) ((List<?>) messages.get("items")).get(0)).keySet().toString()),
					() -> assertEquals("[id, name, owner]", ((Map<?, ?>) ((List<?>) members.get("items")).get(0)).keySet().toString()),
					() -> assertEquals(List.of(Map.of("id", carol.getId(), "name", "carol Contact", "canMention", Boolean.FALSE, "reason", "not_member")),
										users.get("items")),
					() -> assertEquals(Map.of("digest", Boolean.TRUE), preferences),
					() -> assertEquals("{\"digest\":false}", new Request("POST", "/preferences").as(bobby).json("{\"digest\":false}").send().body),
					() -> assertEquals("{}", new Request("POST", "/threads/" + threadId + "/settings").as(bobby).json("{\"muted\":true}").send().body),
					() -> assertEquals(Boolean.TRUE, json(new Request("GET", "/threads/" + threadId).as(bobby).send()).get("muted")));
	}

	@Test
	void aDeletedMessagesTextIsInNoAnswer() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));
		String messageId = messageId(post(alice, "/messages", message(threadId, "SECRET-TEXT")));
		sql("update ADM_Message set createdTime = dateadd(minute, -16, current_timestamp) where bizId = '" + messageId + "'");
		assertEquals("{}", new Request("POST", "/messages/" + messageId + "/delete").as(alice).json("{}").send().body);

		List<Answer> answers = new ArrayList<>();
		for (UserImpl user : List.of(alice, bobby)) {
			for (String path : new String[] {"/threads", "/threads/" + threadId, "/threads/" + threadId + "/messages", "/threads/" + threadId + "/members",
												"/users?q=a&thread=" + threadId, "/notifications", "/counts"}) {
				answers.add(new Request("GET", path).as(user).send());
			}
		}
		answers.add(new Request("POST", "/messages/" + messageId + "/delete").as(alice).json("{}").send());
		answers.add(new Request("POST", "/messages/" + messageId + "/edit").as(alice).json("{\"text\":\"Again\"}").send());

		for (Answer answer : answers) {
			assertFalse(answer.body.contains("SECRET"), answer.body);
		}
		assertEquals(1L, count("select count(*) from ADM_Message where text = 'SECRET-TEXT'"), "the content is kept for auditors");
	}

	@Test
	void aRefusedOrFailedPostPushesNothingAndChangesNothing() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}"));
		Receiver receiver = receiver(bobby);

		Answer blank = new Request("POST", "/messages").as(alice).json(message(threadId, " ")).send();
		sql("create trigger cockpit_test_failing_notification before insert on ADM_Notification for each row call \"" + FailingInsert.class.getName() + "\"");
		Answer failed;
		try {
			failed = new Request("POST", "/messages").as(alice).json(message(threadId, "Never")).send();
		}
		finally {
			sql("drop trigger cockpit_test_failing_notification");
		}

		assertAll(() -> assertEquals(400, blank.status),
					() -> assertEquals(500, failed.status, failed.body),
					() -> assertTrue(failed.body.startsWith("{\"error\":\"An error occurred while processing your request. Reference: "), failed.body),
					() -> assertEquals(0L, count("select count(*) from ADM_Message"), "the message was rolled back with its notification"),
					() -> assertEquals(0L, count("select unreadCount from ADM_MessageThreadMember where userId = '" + bobby.getId() + "'")),
					() -> assertTrue(receiver.messages.isEmpty()));
	}

	@Test
	void aDirectThreadMadeAtTheSameMomentByTheOtherPersonAnswers409() throws Exception {
		String directKey = (alice.getId().compareTo(bobby.getId()) < 0) ? (alice.getId() + ':' + bobby.getId()) : (bobby.getId() + ':' + alice.getId());
		ConcurrentDirectThread.directKey = directKey;
		sql("create trigger cockpit_test_concurrent_direct before insert on ADM_Uniqueness for each row call \"" + ConcurrentDirectThread.class.getName() + "\"");
		Answer raced;
		try {
			raced = post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}");
		}
		finally {
			ConcurrentDirectThread.directKey = null;
			sql("drop trigger cockpit_test_concurrent_direct");
		}
		Answer again = post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}");

		assertAll(() -> assertEquals(409, raced.status, raced.body),
					() -> assertEquals("{\"error\":\"That changed while you were working on it. Look again and try again.\"}", raced.body),
					() -> assertEquals(200, again.status),
					() -> assertEquals(1L, count("select count(*) from ADM_MessageThread"), "one thread, the first one's"));
	}

	// ======== the public user ========

	@Test
	void thePublicUserIsNotChosenNotMentionedAndNotNotified() throws Exception {
		UserImpl publicUser = signedIn("publi" + System.nanoTime());
		makeThePublicUser(publicUser);
		String channelId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + bobby.getId() + "\"]}"));

		Answer direct = post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + publicUser.getId() + "\"}");
		Answer channel = post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[\"" + publicUser.getId() + "\"]}");
		Answer add = post(alice, "/threads/" + channelId + "/members", "{\"add\":[\"" + publicUser.getId() + "\"]}");
		Map<String, Object> posted = json(post(alice, "/messages", "{\"thread\":\"" + channelId + "\",\"text\":\"Hi\",\"mentions\":[\"" + publicUser.getId() + "\"]}"));
		List<Map<String, Object>> found = items(new Request("GET", "/users?q=publi").as(alice).send());

		assertAll(() -> assertEquals("{\"error\":\"That person cannot be added.\"}", direct.body),
					() -> assertEquals(400, channel.status),
					() -> assertEquals(400, add.status),
					() -> assertEquals("[{id=" + publicUser.getId() + ", name=null, reason=ineligible}]", posted.get("dropped").toString()),
					() -> assertEquals(List.of(), found),
					() -> assertEquals(0L, count("select count(*) from ADM_Notification where recipientUserId = '" + publicUser.getId() + "'")));
	}

	@Test
	void aPublicUserCheckThatFailsAnswers500AndChangesNothing() throws Exception {
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"direct\",\"user\":\"" + bobby.getId() + "\"}"));
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository failing = spy(original);
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);
		ProvidedRepositoryFactory.set(failing);
		Answer posted;
		try {
			posted = new Request("POST", "/messages").as(alice).json(message(threadId, "Hi")).send();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		assertEquals(500, posted.status, posted.body);
		assertEquals(0L, count("select count(*) from ADM_Message"));
	}

	// ======== support ========

	/**
	 * An H2 trigger that refuses an insert, so that a request fails after it wrote something.
	 */
	public static final class FailingInsert implements org.h2.api.Trigger {
		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			throw new java.sql.SQLException("test: the insert fails");
		}
	}

	/**
	 * An H2 trigger that, at the request's first uniqueness insert, commits the direct thread of {@link #directKey} on a
	 * connection of its own, as the other person's request would at the same moment.
	 */
	public static final class ConcurrentDirectThread implements org.h2.api.Trigger {
		static volatile String directKey;

		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			String key = directKey;
			if (key != null) {
				directKey = null;
				try (java.sql.Connection other = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
						java.sql.Statement statement = other.createStatement()) {
					statement.executeUpdate("insert into ADM_MessageThread (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, kind, directKey, " +
												"aboutDeleted, createdTime, lastMessageTime) values ('" + UUID.randomUUID() + "', 0, '" +
												new OptimisticLock("u", new java.util.Date()) + "', 'thread', '" + CUSTOMER + "', 'u', 'direct', '" + key +
												"', false, current_timestamp, current_timestamp)");
				}
			}
		}
	}

	private Answer post(UserImpl user, String path, String body) throws Exception {
		return new Request("POST", path).as(user).json(body).send();
	}

	private static String threadId(Answer answer) throws Exception {
		assertEquals(200, answer.status, answer.body);
		Map<String, Object> json = json(answer);
		Object thread = json.get("thread");
		return (String) ((thread instanceof Map<?, ?> map) ? map.get("id") : json.get("id"));
	}

	private static String messageId(Answer answer) throws Exception {
		assertEquals(200, answer.status, answer.body);
		return (String) ((Map<?, ?>) json(answer).get("message")).get("id");
	}

	private static String message(String threadId, String text) {
		return "{\"thread\":\"" + threadId + "\",\"about\":null,\"text\":\"" + text + "\",\"mentions\":[],\"link\":null}";
	}

	/**
	 * A message says where the user can open each document that a record link in its text names, once for each, as the
	 * panel reads such a link: any other text is no link, and only the first documents of a text are checked.
	 */
	@Test
	void aMessageSaysWhereTheUserCanOpenTheRecordsThatItsTextLinksTo() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[]}"));
		String text = "[tag](?a=e&m=admin&d=Tag&i=t1), [again](?a=e&m=admin&d=Tag&i=t2), [setup](?a=e&m=admin&d=Configuration&i=c1), " +
						"[none](?a=e&m=nosuch&d=Tag&i=t1), ?a=e&m=admin&d=Contact&i=c1 and [list](?a=l&m=admin&q=qTags)";

		Map<String, Object> posted = json(new Request("POST", "/messages").as(alice).uxui("external").json(message(threadId, text)).send());

		assertEquals(Map.of("admin.Tag", textLink("admin", "Tag", "elsewhere"),
									"admin.Configuration", textLink("admin", "Configuration", "nowhere"),
									"nosuch.Tag", textLink("nosuch", "Tag", "nowhere")),
						((Map<?, ?>) posted.get("message")).get("links"));
		String path = "/threads/" + threadId + "/messages";
		assertEquals(Map.of("admin.Tag", textLink("admin", "Tag", "here"),
									"admin.Configuration", textLink("admin", "Configuration", "nowhere"),
									"nosuch.Tag", textLink("nosuch", "Tag", "nowhere")),
						items(new Request("GET", path).as(alice).uxui("desktop").send()).get(0).get("links"));

		StringBuilder many = new StringBuilder();
		for (int i = 0; i < 30; i++) {
			many.append("[x](?a=e&m=admin&d=D").append(i).append("&i=1)");
		}
		post(alice, "/messages", message(threadId, many.toString()));
		Map<?, ?> links = (Map<?, ?>) items(new Request("GET", path).as(alice).send()).get(0).get("links");
		assertEquals(20, links.size());
		assertTrue(links.containsKey("admin.D19"), links.toString());

		post(alice, "/messages", message(threadId, "no link"));
		assertEquals(Map.of(), items(new Request("GET", path).as(alice).send()).get(0).get("links"));
	}

	/**
	 * A record link in a message's text that names a module which only references the document is sent with the module
	 * that owns it, by the name that the text gives.
	 */
	@Test
	void aTextLinkByAReferencingModuleOpensByTheModuleThatOwnsItsDocument() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		String threadId = threadId(post(alice, "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[]}"));
		post(alice, "/messages", message(threadId, "[tag](?a=e&m=kitchensink&d=Tag&i=t1)"));

		reference("Tag", () -> {
			for (String[] expected : new String[][] {{"external", "elsewhere"}, {"desktop", "here"}}) {
				assertEquals(Map.of("kitchensink.Tag", textLink("admin", "Tag", expected[1])),
								items(new Request("GET", "/threads/" + threadId + "/messages").as(alice).uxui(expected[0]).send()).get(0).get("links"));
			}
		});
	}

	private static Map<String, String> textLink(String module, String document, String access) {
		return Map.of("module", module, "document", document, "access", access);
	}

	private static Object accessOf(Map<?, ?> threadOrMessage) {
		return ((Map<?, ?>) threadOrMessage.get("about")).get("access");
	}

	private static String about(org.skyve.domain.Bean bean) {
		return "{\"module\":\"" + bean.getBizModule() + "\",\"document\":\"" + bean.getBizDocument() + "\",\"bizId\":\"" + bean.getBizId() + "\"}";
	}

	/** The rows a GET must not change: the messages' tables, read marks and counters included. */
	private static String state() {
		StringBuilder result = new StringBuilder();
		for (String sql : new String[] {"select bizId, bizVersion, lastMessageTime, aboutDeleted, aboutBizKey from ADM_MessageThread order by bizId",
										"select bizId, bizVersion, lastReadTime, unreadCount, muted, notifyAll from ADM_MessageThreadMember order by bizId",
										"select bizId, bizVersion, text from ADM_Message order by bizId",
										"select bizId, readTime from ADM_Notification order by bizId",
										"select bizId, messageId from ADM_MessageDeletion order by bizId",
										"select bizId, bizVersion, cockpit_digest from ADM_SecurityUser order by bizId"}) {
			for (Object[] row : CORE.getPersistence().newSQL(sql).tupleResults()) {
				result.append(java.util.Arrays.toString(row)).append('\n');
			}
		}
		return result.toString();
	}

	private static long count(String sql) {
		Number result = CORE.getPersistence().newSQL(sql).scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	private static void sql(String statement) {
		Persistence p = CORE.getPersistence();
		p.newSQL(statement).execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	private static String aboutBizKey(String threadId) {
		return Objects.requireNonNull(CORE.getPersistence().newSQL("select aboutBizKey from ADM_MessageThread where bizId = :id")
																.putParameter("id", threadId, false)
																.scalarResult(String.class));
	}

	/** A record everyone with BasicUser reads. */
	private static Contact contact(String name) {
		Contact result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		result.setName(name);
		return commit(result);
	}

	/**
	 * Commits a security user with a cockpit role and a contact of their name and " Contact", and signs them in as the
	 * servlet would find them: their roles and permissions read as they are now.
	 */
	private static UserImpl signedIn(String userName) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(userName);
		Objects.requireNonNull(user.getContact()).setName(userName + " Contact");
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(null);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		user.addRolesElement(role);
		commit(user);
		UserImpl result = Objects.requireNonNull(ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(CUSTOMER + '/' + userName));
		assertTrue(ProvidedRepositoryFactory.getNullSafe().populatePermissions(result));
		return result;
	}

	/** Makes the user the customer's public user; saving the new configuration tells the repository its name. */
	private static void makeThePublicUser(UserImpl user) {
		modules.admin.Configuration.ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(modules.admin.Startup.StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(CORE.getPersistence().retrieve(AdminDocument.USER, user.getId()));
		commit(configuration);
	}
}
