package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atMost;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.CockpitMessages.RecordReference;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.PushMessage;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Tag;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests {@link DefaultCockpitMessages} over H2, as the servlet calls it: on the thread's persistence, as the signed-in
 * user, with people committed as security users so that the eligibility check resolves them. Threads and channels and
 * their member rules; posting (counters, notifications, mentions, the thread's time, the pushes it returns); record
 * threads and their read check; editing and deleting and their effects; reading; the digest preference; and two first
 * posts at once kept single by the unique constraints.
 */
@SuppressWarnings({"java:S5960", "java:S1192", "static-method"}) // assertions and repeated JSON keys are test-only
class CockpitMessagesH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String OTHER_ROLE = "admin.ContactViewer";
	private static final String NO_SUCH_THREAD = "That conversation was not found.";

	private final CockpitMessages messages = new DefaultCockpit().messages();
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private User superUser;
	private User alice;
	private User bob;
	private User carol;

	@BeforeEach
	void switchTheCockpitOnAndMakePeople() {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		alice = person("alice");
		bob = person("bobby");
		carol = person("carol");
	}

	@AfterEach
	void switchTheCockpitOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
	}

	// ======== direct threads and channels ========

	@Test
	void aDirectThreadIsMadeOnceAndAnsweredAgainToEitherPerson() {
		CockpitResult<Map<String, Object>> made = as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(bob.getId())));
		CockpitResult<Map<String, Object>> again = as(bob, m -> m.createThread(bob, Kind.direct, null, List.of(alice.getId())));

		Map<String, Object> thread = answer(made);
		assertAll(() -> assertEquals("[id, kind, name, members, member, owner, unread, muted, notifyAll, last, about]", thread.keySet().toString()),
					() -> assertEquals("direct", thread.get("kind")),
					() -> assertEquals("bobby Contact", thread.get("name"), "the other person's name"),
					() -> assertEquals(Long.valueOf(2), thread.get("members")),
					() -> assertEquals(Boolean.TRUE, thread.get("member")),
					() -> assertEquals(Boolean.FALSE, thread.get("owner")),
					() -> assertEquals(Integer.valueOf(0), thread.get("unread")),
					() -> assertNull(thread.get("about")),
					() -> assertEquals(List.of(pushOf(thread.get("id"), alice, bob)), describe(made.pushes())),
					() -> assertEquals(thread.get("id"), answer(again).get("id"), "the same thread"),
					() -> assertEquals("alice Contact", answer(again).get("name")),
					() -> assertEquals(List.of(), again.pushes(), "nothing changed"));
	}

	@Test
	void aDirectThreadIsRefusedWithoutExactlyOneOtherEligiblePersonInTheDataGroup() {
		DataGroup group = dataGroup("Group A");
		User grouped = person("grouped", group, COCKPIT_ROLE);
		User viewer = securityUser("viewer", null, OTHER_ROLE);

		assertAll(() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(alice.getId())))),
					() -> assertRefused(400, "The request is not valid.", as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(bob.getId(), carol.getId())))),
					() -> assertRefused(400, "The request is not valid.", as(alice, m -> m.createThread(alice, Kind.direct, null, List.of()))),
					() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(viewer.getId())))),
					() -> assertRefused(400, "That person cannot be added.", as(grouped, m -> m.createThread(grouped, Kind.direct, null, List.of(alice.getId())))),
					() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(UUID.randomUUID().toString())))),
					() -> assertRefused(400, "The request is not valid.", as(alice, m -> m.createThread(alice, Kind.record, null, List.of()))),
					() -> assertEquals(Integer.valueOf(200), Integer.valueOf(as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(grouped.getId()))).status()),
										"a person with no data group chooses from any"));
	}

	@Test
	void aChannelIsOwnedByItsCreatorWhoIsAMember() {
		CockpitResult<Map<String, Object>> made = as(alice, m -> m.createThread(alice, Kind.channel, "  Team  ", List.of(bob.getId(), bob.getId(), alice.getId())));

		Map<String, Object> thread = answer(made);
		String threadId = (String) thread.get("id");
		assertAll(() -> assertEquals("channel", thread.get("kind")),
					() -> assertEquals("Team", thread.get("name"), "trimmed"),
					() -> assertEquals(Long.valueOf(2), thread.get("members")),
					() -> assertEquals(Boolean.TRUE, thread.get("owner")),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob)), describe(made.pushes())),
					() -> assertEquals(List.of(Map.of("id", alice.getId(), "name", "alice Contact", "owner", Boolean.TRUE),
												Map.of("id", bob.getId(), "name", "bobby Contact", "owner", Boolean.FALSE)),
										answer(as(bob, m -> m.members(bob, threadId))).get("items")),
					() -> assertEquals(Boolean.FALSE, answer(as(bob, m -> m.thread(bob, threadId))).get("owner")));
	}

	@Test
	void aChannelNeedsATitleAndEligibleMembers() {
		User viewer = securityUser("viewer", null, OTHER_ROLE);

		assertAll(() -> assertRefused(400, "A channel needs a name of 1 to 100 characters.", as(alice, m -> m.createThread(alice, Kind.channel, "   ", List.of()))),
					() -> assertRefused(400, "A channel needs a name of 1 to 100 characters.", as(alice, m -> m.createThread(alice, Kind.channel, null, List.of()))),
					() -> assertRefused(400, "A channel needs a name of 1 to 100 characters.", as(alice, m -> m.createThread(alice, Kind.channel, "x".repeat(101), List.of()))),
					() -> assertEquals(200, as(alice, m -> m.createThread(alice, Kind.channel, "x".repeat(100), List.of())).status()),
					() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.createThread(alice, Kind.channel, "Team", List.of(viewer.getId())))));
	}

	@Test
	void onlyTheOwnerChangesMembersAndHandsTheChannelOn() {
		String threadId = channel(alice, "Team", bob);

		assertAll(() -> assertRefused(403, "Only the owner of a channel can do that.", as(bob, m -> m.changeMembers(bob, threadId, List.of(carol.getId()), List.of()))),
					() -> assertRefused(403, "Only the owner of a channel can do that.", as(bob, m -> m.handOver(bob, threadId, bob.getId()))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(carol, m -> m.changeMembers(carol, threadId, List.of(carol.getId()), List.of()))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(carol, m -> m.handOver(carol, threadId, carol.getId()))),
					() -> assertRefused(409, "Hand the channel to someone else before you leave it.",
										as(alice, m -> m.changeMembers(alice, threadId, List.of(), List.of(alice.getId())))),
					() -> assertRefused(409, "Hand the channel to someone else before you leave it.", as(alice, m -> m.leave(alice, threadId))),
					() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.handOver(alice, threadId, carol.getId()))),
					() -> assertRefused(400, "That person cannot be added.", as(alice, m -> m.handOver(alice, threadId, alice.getId()))));

		CockpitResult<Map<String, Object>> added = as(alice, m -> m.changeMembers(alice, threadId, List.of(carol.getId()), List.of()));
		CockpitResult<Map<String, Object>> handed = as(alice, m -> m.handOver(alice, threadId, bob.getId()));

		assertAll(() -> assertEquals(Map.of(), answer(added)),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob, carol)), describe(added.pushes())),
					() -> assertEquals(Map.of(), answer(handed)),
					() -> assertEquals(Boolean.TRUE, answer(as(bob, m -> m.thread(bob, threadId))).get("owner")),
					() -> assertEquals(Map.of(), answer(as(alice, m -> m.leave(alice, threadId))), "the former owner can leave"),
					() -> assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.thread(alice, threadId))));
	}

	@Test
	void aRemovedMemberLosesAccessAndTheirNotificationsOfTheChannelAtOnce() {
		String threadId = channel(alice, "Team", bob, carol);
		as(alice, m -> m.post(alice, threadId, null, "Hi @bob", List.of(bob.getId()), null));
		assertEquals(1L, notificationCount(bob));

		CockpitResult<Map<String, Object>> removed = as(alice, m -> m.changeMembers(alice, threadId, List.of(), List.of(bob.getId(), UUID.randomUUID().toString())));

		assertAll(() -> assertEquals(List.of(pushOf(threadId, alice, bob, carol)), describe(removed.pushes()), "the members before and after"),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.thread(bob, threadId))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.messages(bob, threadId, null, null, 30))),
					() -> assertEquals(0L, notificationCount(bob)),
					() -> assertEquals(0L, as(bob, m -> Long.valueOf(m.countUnreadMessages(bob))).longValue()),
					() -> assertEquals(Long.valueOf(2), answer(as(alice, m -> m.thread(alice, threadId))).get("members")));
	}

	@Test
	void aChannelOf500MembersTakesNoMore() {
		String threadId = channel(alice, "Big", bob);
		Persistence p = CORE.getPersistence();
		// members as rows: the cap counts rows, and 498 security users would cost nothing more to the rule
		for (int i = 0; i < MessageLimits.MAX_CHANNEL_MEMBERS - 2; i++) {
			p.newSQL("insert into ADM_MessageThreadMember (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, threadId, userId, unreadCount, muted, notifyAll) " +
						"values ('" + UUID.randomUUID() + "', 0, '" + lock() + "', 'member', '" + CUSTOMER + "', 'u', '" + threadId + "', '" + UUID.randomUUID() +
						"', 0, false, false)").execute();
		}

		assertAll(() -> assertRefused(409, "A channel can have at most 500 members.", as(alice, m -> m.changeMembers(alice, threadId, List.of(carol.getId()), List.of()))),
					() -> assertEquals(200, as(alice, m -> m.changeMembers(alice, threadId, List.of(carol.getId()), List.of(bob.getId()))).status(),
										"one in, one out"));
	}

	@Test
	void aChannelOfMoreThan500IsNotMade() {
		List<String> crowd = new ArrayList<>(MessageLimits.MAX_CHANNEL_MEMBERS);
		for (int i = 0; i < MessageLimits.MAX_CHANNEL_MEMBERS; i++) {
			crowd.add(UUID.randomUUID().toString());
		}

		assertRefused(409, "A channel can have at most 500 members.", as(alice, m -> m.createThread(alice, Kind.channel, "Crowd", crowd)));
	}

	@Test
	void settingsAndDeletesOfAThreadOrMessageTheUserCannotReachAreNotFound() {
		String threadId = direct(alice, bob);
		String messageId = post(alice, threadId, "Ours");

		assertAll(() -> assertRefused(404, NO_SUCH_THREAD, as(carol, m -> m.settings(carol, threadId, Boolean.TRUE, null))),
					() -> assertRefused(404, "That message was not found.", as(carol, m -> m.delete(carol, messageId))),
					() -> assertRefused(404, "That message was not found.", as(alice, m -> m.delete(alice, UUID.randomUUID().toString()))),
					() -> assertEquals(1L, messageCount(threadId)));
	}

	@Test
	void aRecordThreadWhoseRecordIsNoLongerNamedReadsAsDeleted() {
		Contact contact = contact("Acme");
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact), "Hi", List.of(), null))));
		sql("update ADM_MessageThread set aboutBizId = null where bizId = '" + threadId + "'");

		assertEquals(Boolean.TRUE, ((Map<?, ?>) answer(as(alice, m -> m.thread(alice, threadId))).get("about")).get("deleted"));
	}

	@Test
	void aMemberLeavesAChannelButNobodyLeavesADirectThread() {
		String channelId = channel(alice, "Team", bob);
		String directId = direct(alice, bob);

		assertAll(() -> assertRefused(400, "The request is not valid.", as(bob, m -> m.leave(bob, directId))),
					() -> assertEquals(Map.of(), answer(as(bob, m -> m.leave(bob, channelId)))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.leave(bob, channelId))));
	}

	// ======== the thread list ========

	@Test
	void theListIsTheUsersThreadsMostRecentFirstWithEmptyDirectThreadsLeftOut() {
		String empty = direct(alice, bob);
		String quietChannel = channel(alice, "Quiet");
		String talked = direct(alice, carol);
		post(alice, talked, "Hello");
		channel(bob, "Not Alice's");

		List<Object> listed = ids(as(alice, m -> m.threads(alice, null, null, null, 30)));

		assertEquals(Set.of(talked, quietChannel), new java.util.HashSet<>(listed), "an empty channel is listed, an empty direct thread is not");
		assertEquals(2, listed.size());
		assertFalse(listed.contains(empty));
	}

	@Test
	void theListPagesThroughEqualLastTimesAndQIsInTheQuery() {
		List<String> channels = new ArrayList<>();
		for (int i = 0; i < 7; i++) {
			channels.add(channel(alice, "Team " + i));
		}
		String other = channel(alice, "Lunch 100%");
		Timestamp same = minutesAgo(5);
		CORE.getPersistence().newSQL("update ADM_MessageThread set lastMessageTime = :t").putParameter("t", same).execute();
		channels.sort((a, b) -> b.compareTo(a));

		List<Object> paged = new ArrayList<>();
		Map<String, Object> page = answer(as(alice, m -> m.threads(alice, "team", null, null, 3)));
		paged.addAll(itemIds(page));
		while (Boolean.TRUE.equals(page.get("more"))) {
			Object lastId = paged.get(paged.size() - 1);
			page = answer(as(alice, m -> m.threads(alice, "team", same, (String) lastId, 3)));
			paged.addAll(itemIds(page));
		}

		assertAll(() -> assertEquals(new ArrayList<>(channels), paged, "every match once, (last, id) descending, more right on the last page"),
					() -> assertEquals(List.of(other), ids(as(alice, m -> m.threads(alice, "100%", null, null, 30)))),
					() -> assertEquals(List.of(), ids(as(alice, m -> m.threads(alice, "10_%", null, null, 30))), "% and _ match as typed"));
	}

	@Test
	void qMatchesTheOtherPersonsNameInADirectThreadAndARecordsBizKey() {
		String direct = direct(alice, bob);
		post(alice, direct, "Hi");
		Contact contact = contact("Zebra Holdings");
		String recordThreadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact), "About it", List.of(), null))));

		assertAll(() -> assertEquals(List.of(direct), ids(as(alice, m -> m.threads(alice, "BOBBY CON", null, null, 30)))),
					() -> assertEquals(List.of(recordThreadId), ids(as(alice, m -> m.threads(alice, "zebra", null, null, 30)))),
					() -> assertEquals(List.of(), ids(as(alice, m -> m.threads(alice, "alice", null, null, 30))), "not the user's own name"));
	}

	// ======== posting ========

	@Test
	void aDirectMessageCountsForTheOtherMemberAndNotifiesThem() {
		DataGroup group = dataGroup("Bob's");
		User grouped = person("grouped", group, COCKPIT_ROLE);
		String threadId = direct(alice, grouped);

		CockpitResult<Map<String, Object>> posted = as(alice, m -> m.post(alice, threadId, null, "Hello **there**", List.of(), null));

		Map<String, Object> answer = answer(posted);
		@SuppressWarnings("unchecked")
		Map<String, Object> message = (Map<String, Object>) answer.get("message");
		@SuppressWarnings("unchecked")
		Map<String, Object> thread = (Map<String, Object>) answer.get("thread");
		assertAll(() -> assertEquals("[message, thread, dropped]", answer.keySet().toString()),
					() -> assertEquals("[id, thread, author, text, mentions, about, created, edited, deleted, editableUntil]", message.keySet().toString()),
					() -> assertEquals("Hello **there**", message.get("text"), "stored as typed"),
					() -> assertEquals(Map.of("id", alice.getId(), "name", "alice Contact"), message.get("author")),
					() -> assertNotNull(message.get("editableUntil"), "the author's own, in the window"),
					() -> assertEquals(message.get("created"), thread.get("last")),
					() -> assertEquals(Integer.valueOf(0), thread.get("unread")),
					() -> assertEquals(List.of(), answer.get("dropped")),
					() -> assertEquals(List.of(pushOf(threadId, grouped, alice), "activity " + idsOf(grouped)), describe(posted.pushes())),
					() -> assertEquals(1L, as(grouped, m -> Long.valueOf(m.countUnreadMessages(grouped))).longValue()),
					() -> assertEquals(0L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue()),
					() -> assertEquals(0L, new DefaultCockpit().countUnreadNotifications(grouped), "counted once, in messages"),
					() -> assertEquals(message.get("created"), answer(as(alice, m -> m.messages(alice, threadId, null, null, 30))).get("readUpTo"),
										"the author has read up to their message"));
	}

	@Test
	void aDirectMessagesNotificationIsTheRecipientsAndQuotesTheMessage() {
		DataGroup group = dataGroup("Bob's");
		User grouped = person("grouped", group, COCKPIT_ROLE);
		String threadId = direct(alice, grouped);

		String messageId = answerId(as(alice, m -> m.post(alice, threadId, null, "Hello **there**", List.of(), null)));

		Notification notification = onlyNotification(grouped);
		assertAll(() -> assertEquals(Notification.Kind.message, notification.getKind()),
					() -> assertEquals("alice Contact", notification.getTitle(), "a direct thread's notification is titled by its author"),
					() -> assertEquals("Hello **there**", notification.getText()),
					() -> assertEquals(threadId, notification.getLinkThreadId()),
					() -> assertEquals(messageId, notification.getLinkMessageId()),
					() -> assertEquals(alice.getId(), notification.getFromUserId()),
					() -> assertEquals(grouped.getId(), notification.getBizUserId(), "the recipient's"),
					() -> assertEquals(group.getBizId(), notification.getBizDataGroupId(), "the recipient's"));
	}

	@Test
	void aLongMessagesNotificationHoldsAnExcerpt() {
		String threadId = direct(alice, bob);
		String text = "x".repeat(MessageLimits.MAX_TEXT_LENGTH);

		post(alice, threadId, text);

		assertEquals("x".repeat(MessageLimits.EXCERPT_LENGTH - 1) + '…', onlyNotification(bob).getText());
	}

	@Test
	void aChannelMessageNotifiesTheMentionedAndThoseWhoAskedForEveryMessageButNeverTheMutedOrTheAuthor() {
		User dave = person("david");
		User erin = person("erinn");
		String threadId = channel(alice, "Team", bob, carol, dave, erin);
		as(carol, m -> m.settings(carol, threadId, null, Boolean.TRUE));
		as(dave, m -> m.settings(dave, threadId, Boolean.TRUE, Boolean.TRUE));
		as(erin, m -> m.settings(erin, threadId, null, Boolean.TRUE));

		CockpitResult<Map<String, Object>> posted = as(alice, m -> m.post(alice, threadId, null, "@bob @dave @erin @alice",
																			List.of(bob.getId(), dave.getId(), bob.getId(), erin.getId(), alice.getId()), null));

		@SuppressWarnings("unchecked")
		Map<String, Object> message = (Map<String, Object>) answer(posted).get("message");
		assertAll(() -> assertEquals(Notification.Kind.mention, onlyNotification(bob).getKind()),
					() -> assertEquals("Team", onlyNotification(bob).getTitle(), "a channel's notification is titled by the channel"),
					() -> assertEquals(Notification.Kind.message, onlyNotification(carol).getKind(), "notify me of every message"),
					() -> assertEquals(0L, notificationCount(dave), "a mention does not override a mute"),
					() -> assertEquals(Notification.Kind.mention, onlyNotification(erin).getKind(), "one notification, the mention"),
					() -> assertEquals(0L, notificationCount(alice), "never the author"),
					() -> assertEquals(List.of(Map.of("id", bob.getId(), "name", "bobby Contact"), Map.of("id", dave.getId(), "name", "david Contact"),
												Map.of("id", erin.getId(), "name", "erinn Contact")),
										message.get("mentions"), "each once, the author's own left out"),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob, carol, dave, erin), "activity " + idsOf(bob, carol, erin)), describe(posted.pushes())),
					() -> assertEquals(0L, as(dave, m -> Long.valueOf(m.countUnreadMessages(dave))).longValue(), "a muted thread is left out of the badge"),
					() -> assertEquals(1, unreadCount(threadId, dave), "the counter rises for a muted member too"));
	}

	@Test
	void aMentionThatFailsTheRulesIsDroppedWithItsReasonAndTheMessagePosts() {
		User viewer = securityUser("viewer", null, OTHER_ROLE);
		String channelId = channel(alice, "Team", bob);
		String directId = direct(alice, bob);

		Map<String, Object> inChannel = answer(as(alice, m -> m.post(alice, channelId, null, "Hi all",
																		List.of(carol.getId(), viewer.getId(), bob.getId()), null)));
		Map<String, Object> inDirect = answer(as(alice, m -> m.post(alice, directId, null, "Hi @bob", List.of(bob.getId()), null)));

		assertAll(() -> assertEquals(List.of(Map.of("id", carol.getId(), "name", "carol Contact", "reason", "not_member"),
												dropped(viewer, null, "ineligible")),
										inChannel.get("dropped"), "a name only for a person the author may choose"),
					() -> assertEquals(1, ((List<?>) ((Map<?, ?>) inChannel.get("message")).get("mentions")).size()),
					() -> assertEquals(0L, notificationCount(carol)),
					() -> assertEquals(List.of(Map.of("id", bob.getId(), "name", "bobby Contact", "reason", "direct")), inDirect.get("dropped")),
					() -> assertEquals(List.of(), ((Map<?, ?>) inDirect.get("message")).get("mentions")));
	}

	@Test
	void aMessageMentionsAtMost20People() {
		List<User> people = new ArrayList<>();
		for (int i = 0; i < MessageLimits.MAX_MENTIONS + 1; i++) {
			people.add(person("people" + i));
		}
		String threadId = channel(alice, "Crowd", people.toArray(new User[0]));
		List<String> mentioned = new ArrayList<>();
		for (User person : people) {
			mentioned.add(person.getId());
		}

		Map<String, Object> posted = answer(as(alice, m -> m.post(alice, threadId, null, "Everyone", mentioned, null)));

		User last = people.get(MessageLimits.MAX_MENTIONS);
		assertAll(() -> assertEquals(MessageLimits.MAX_MENTIONS, ((List<?>) ((Map<?, ?>) posted.get("message")).get("mentions")).size()),
					() -> assertEquals(List.of(dropped(last, null, "limit")), posted.get("dropped"), "beyond the 20th, no name: nobody is looked up"),
					() -> assertEquals(0L, notificationCount(last)));
	}

	@Test
	void aRecipientWhoIsNoLongerEligibleGetsNoNotificationThoughTheirCounterRises() {
		String threadId = direct(alice, bob);
		sql("update ADM_SecurityUserRole set roleName = '" + OTHER_ROLE + "' where parent_id = '" + bob.getId() + "'");
		// the eligibility check reads roles on a connection of its own
		commitNow();

		CockpitResult<Map<String, Object>> posted = as(alice, m -> m.post(alice, threadId, null, "Still there?", List.of(), null));

		assertAll(() -> assertEquals(0L, notificationCount(bob)),
					() -> assertEquals(1, unreadCount(threadId, bob)),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob)), describe(posted.pushes()), "no activity push"));
	}

	@Test
	void aTextIsCheckedAndATargetIsOneThreadOrOneRecord() {
		String threadId = direct(alice, bob);
		RecordReference contact = reference(contact("Acme"));

		assertAll(() -> assertRefused(400, "Write something before you send.", as(alice, m -> m.post(alice, threadId, null, " \n\t ", List.of(), null))),
					() -> assertRefused(400, "A message can have at most 8000 characters.",
										as(alice, m -> m.post(alice, threadId, null, "x".repeat(MessageLimits.MAX_TEXT_LENGTH + 1), List.of(), null))),
					() -> assertRefused(400, "The request is not valid.", as(alice, m -> m.post(alice, threadId, null, "a\0b", List.of(), null))),
					() -> assertRefused(400, "A message goes to one conversation or to one record.", as(alice, m -> m.post(alice, threadId, contact, "Hi", List.of(), null))),
					() -> assertRefused(400, "A message goes to one conversation or to one record.", as(alice, m -> m.post(alice, null, null, "Hi", List.of(), null))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(carol, m -> m.post(carol, threadId, null, "Let me in", List.of(), null))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.post(alice, UUID.randomUUID().toString(), null, "Hi", List.of(), null))),
					() -> assertEquals(0L, messageCount(threadId)));
	}

	@Test
	void aLinkIsKeptOnlyWhenTheAuthorCanReadTheRecord() {
		String threadId = direct(alice, bob);
		Contact contact = contact("Acme");
		Tag bobsTag = tag(bob, "Bob's");

		Map<?, ?> linked = (Map<?, ?>) answer(as(alice, m -> m.post(alice, threadId, null, "See @this", List.of(), reference(contact)))).get("message");
		Map<?, ?> unlinked = (Map<?, ?>) answer(as(alice, m -> m.post(alice, threadId, null, "And this", List.of(), reference(bobsTag)))).get("message");

		assertAll(() -> assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", contact.getBizId(), "bizKey", contact.getBizKey()), linked.get("about")),
					() -> assertNull(unlinked.get("about"), "posted without the link"),
					() -> assertEquals("And this", unlinked.get("text")));
	}

	// ======== record threads ========

	@Test
	void aRecordThreadIsMadeByTheFirstPostAndReadByAnyoneWhoCanReadTheRecord() {
		Contact contact = contact("Acme");
		RecordReference about = reference(contact);
		Map<String, Object> none = answer(as(alice, m -> m.recordThread(alice, about)));
		assertTrue(none.containsKey("thread") && (none.get("thread") == null), none.toString());

		Map<String, Object> first = answer(as(alice, m -> m.post(alice, null, about, "Is Acme paying?", List.of(), null)));
		String threadId = threadIdOf(first);
		Map<String, Object> asReader = answer(as(bob, m -> m.thread(bob, threadId)));
		Map<String, Object> byRecord = answer(as(bob, m -> m.recordThread(bob, about)));

		assertAll(() -> assertEquals("record", ((Map<?, ?>) first.get("thread")).get("kind")),
					() -> assertEquals(Map.of("module", "admin", "document", "Contact", "bizId", contact.getBizId(), "bizKey", contact.getBizKey(), "deleted", Boolean.FALSE),
										((Map<?, ?>) first.get("thread")).get("about")),
					() -> assertEquals(contact.getBizKey(), asReader.get("name")),
					() -> assertEquals(Boolean.FALSE, asReader.get("member"), "a reader who has not joined"),
					() -> assertEquals(Integer.valueOf(0), asReader.get("unread")),
					() -> assertEquals(threadId, ((Map<?, ?>) byRecord.get("thread")).get("id")),
					() -> assertEquals(1, ((List<?>) answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("items")).size()),
					() -> assertNull(answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("readUpTo")),
					() -> assertEquals(List.of(), as(bob, m -> m.markRead(bob, threadId)).pushes(), "read does nothing for a reader"));
	}

	@Test
	void aReadersPostOrJoinMakesThemAMember() {
		RecordReference about = reference(contact("Acme"));
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, about, "Is Acme paying?", List.of(), null))));

		Map<String, Object> reply = answer(as(bob, m -> m.post(bob, null, about, "Yes", List.of(), null)));
		as(carol, m -> m.join(carol, threadId));
		String directId = direct(alice, bob);
		assertAll(() -> assertEquals(threadId, threadIdOf(reply), "the one thread of the record"),
					() -> assertEquals(Boolean.TRUE, answer(as(bob, m -> m.thread(bob, threadId))).get("member")),
					() -> assertEquals(Boolean.TRUE, answer(as(carol, m -> m.thread(carol, threadId))).get("member")),
					() -> assertEquals(Long.valueOf(3), answer(as(carol, m -> m.thread(carol, threadId))).get("members")),
					() -> assertRefused(400, "The request is not valid.", as(alice, m -> m.join(alice, directId))));
	}

	@Test
	void aRecordTheUserCannotReadGivesNothingAndTheSameAnswerAsNoThread() {
		Tag alicesTag = tag(alice, "Alice's");
		RecordReference about = reference(alicesTag);
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, about, "Mine", List.of(), null))));
		String unknown = UUID.randomUUID().toString();

		assertAll(() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.thread(bob, threadId))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.messages(bob, threadId, null, null, 30))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.members(bob, threadId))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.join(bob, threadId))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.users(bob, "a", threadId, null))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.recordThread(bob, about))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.post(bob, null, about, "Let me in", List.of(), null))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.post(bob, threadId, null, "Let me in", List.of(), null))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.thread(bob, unknown))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.recordThread(bob, new RecordReference("admin", "Contact", unknown)))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.recordThread(bob, new RecordReference("noSuchModule", "Contact", unknown)))),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.recordThread(bob, new RecordReference("admin", "NoSuchDocument", unknown)))),
					() -> assertEquals(1L, messageCount(threadId), "nothing was posted"));
	}

	/**
	 * Only the first 20 distinct people are judged, so a post of about 1,600 ids makes at most 20 lookups: here the 20
	 * judged are members of the channel, and the 10 members named after the random ids are dropped as {@code limit}
	 * without being looked up.
	 */
	@Test
	void aPostLooksUpAtMost20MentionsWhateverItSends() {
		List<User> people = new ArrayList<>();
		for (int i = 0; i < 30; i++) {
			people.add(person("crowd" + i));
		}
		String threadId = channel(alice, "Crowd", people.toArray(new User[0]));
		List<String> ids = new ArrayList<>();
		for (int i = 0; i < 20; i++) {
			ids.add(people.get(i).getId());
		}
		for (int i = 0; i < 1_570; i++) {
			ids.add(UUID.randomUUID().toString());
		}
		for (int i = 20; i < 30; i++) {
			ids.add(people.get(i).getId());
		}
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository watched = spy(original);
		ProvidedRepositoryFactory.set(watched);
		Map<String, Object> posted;
		try {
			posted = answer(as(alice, m -> m.post(alice, threadId, null, "Everyone", ids, null)));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		List<?> dropped = (List<?>) posted.get("dropped");
		assertAll(() -> verify(watched, atMost(MessageLimits.MAX_MENTIONS)).populatePermissions(any(User.class)),
					() -> assertEquals(MessageLimits.MAX_MENTIONS, ((List<?>) ((Map<?, ?>) posted.get("message")).get("mentions")).size()),
					() -> assertEquals(1_580, dropped.size()),
					() -> assertEquals(dropped(people.get(29), null, "limit"), dropped.get(dropped.size() - 1)));
	}

	/**
	 * A member who can no longer read a record that still exists is not notified of its thread's messages (not even
	 * with "notify me of every message"), is not counted in the badge, and does not see the thread in their list; once
	 * they can read the record again, the thread is theirs again with the messages they missed counted.
	 */
	@Test
	void aMemberWhoLostAccessToTheRecordIsNeitherNotifiedNorCountedNorListedUntilAccessReturns() {
		Tag tag = tag(alice, "Moving");
		RecordReference about = reference(tag);
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, about, "Mine", List.of(), null))));
		as(alice, m -> m.settings(alice, threadId, null, Boolean.TRUE));
		sql("update ADM_MessageThreadMember set unreadCount = 3 where userId = '" + alice.getId() + "'");
		assertEquals(3L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue());

		sql("update ADM_Tag set bizUserId = '" + bob.getId() + "' where bizId = '" + tag.getBizId() + "'");
		long countWithoutAccess = as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue();
		CockpitResult<Map<String, Object>> posted = as(bob, m -> m.post(bob, null, about, "Alice cannot see this", List.of(alice.getId()), null));

		assertAll(() -> assertEquals(0L, countWithoutAccess, "left out of the badge at once"),
					() -> assertEquals(0L, notificationCount(alice), "not even for every message"),
					() -> assertEquals(4, unreadCount(threadId, alice), "the stored counter rises; the badge leaves it out"),
					() -> assertEquals(0L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue()),
					() -> assertEquals(List.of(dropped(alice, "alice Contact", "cannot_read")), answer(posted).get("dropped")),
					() -> assertFalse(ids(as(alice, m -> m.threads(alice, null, null, null, 30))).contains(threadId)),
					() -> assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.thread(alice, threadId))));

		sql("update ADM_Tag set bizUserId = '" + alice.getId() + "' where bizId = '" + tag.getBizId() + "'");

		assertAll(() -> assertEquals(List.of(threadId), ids(as(alice, m -> m.threads(alice, null, null, null, 30)))),
					() -> assertEquals(200, as(alice, m -> m.thread(alice, threadId)).status()),
					() -> assertEquals(4L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue(), "counted again"));
	}

	/**
	 * The list and the badge retrieve a record thread's record only when the user's permission on its document leaves
	 * it open: a contact (read in customer scope) is not retrieved, a tag (read in user scope) is.
	 */
	@Test
	@SuppressWarnings("resource") // the persistence owns its session and the session factory
	void theListAndTheBadgeRetrieveARecordOnlyWhenItsDocumentsScopeLeavesItOpen() {
		Contact contact = contact("Acme");
		Tag tag = tag(alice, "Mine");
		String contactThread = threadIdOf(answer(as(bob, m -> m.post(bob, null, reference(contact), "Hi", List.of(alice.getId()), null))));
		String tagThread = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(tag), "Mine", List.of(), null))));
		sql("update ADM_MessageThreadMember set unreadCount = 1 where userId = '" + alice.getId() + "'");
		org.hibernate.stat.Statistics statistics = ((org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence) AbstractPersistence.get())
														.getSession().getSessionFactory().getStatistics();
		boolean enabled = statistics.isStatisticsEnabled();
		statistics.setStatisticsEnabled(true);
		long contacts;
		long tags;
		long count;
		List<Object> listed;
		try {
			CORE.getPersistence().evictAllCached();
			CORE.getPersistence().evictAllSharedCache();
			long contactsBefore = statistics.getEntityStatistics("adminContact").getLoadCount();
			long tagsBefore = statistics.getEntityStatistics("adminTag").getLoadCount();
			count = as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue();
			listed = ids(as(alice, m -> m.threads(alice, null, null, null, 30)));
			contacts = statistics.getEntityStatistics("adminContact").getLoadCount() - contactsBefore;
			tags = statistics.getEntityStatistics("adminTag").getLoadCount() - tagsBefore;
		}
		finally {
			statistics.setStatisticsEnabled(enabled);
		}

		long contactLoads = contacts;
		long tagLoads = tags;
		long badge = count;
		assertAll(() -> assertEquals(0L, contactLoads, "a contact is read in customer scope: no retrieve"),
					() -> assertTrue(tagLoads > 0L, "a tag is read in user scope: retrieved"),
					() -> assertEquals(2L, badge),
					() -> assertEquals(Set.of(contactThread, tagThread), new java.util.HashSet<>(listed)));
	}

	/**
	 * A record thread whose record's document the user cannot read, or whose module or document the customer no longer
	 * has, is judged by retrieving: here no such record is found, so the thread reads as its record's being gone, and
	 * its member still lists and counts it.
	 */
	@Test
	void aRecordOfADocumentTheUserCannotReadOrThatIsGoneIsJudgedByRetrieving() {
		String unreadable = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact("Acme")), "Hi", List.of(), null))));
		String removed = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact("Beta")), "Hi", List.of(), null))));
		// BasicUser has no privilege on admin.Audit
		sql("update ADM_MessageThread set aboutDocumentName = 'Audit', aboutBizId = '" + UUID.randomUUID() + "' where bizId = '" + unreadable + "'");
		sql("update ADM_MessageThread set aboutDocumentName = 'NoSuchDocument' where bizId = '" + removed + "'");
		sql("update ADM_MessageThreadMember set unreadCount = 1 where userId = '" + alice.getId() + "'");

		assertAll(() -> assertEquals(Set.of(unreadable, removed), new java.util.HashSet<>(ids(as(alice, m -> m.threads(alice, null, null, null, 30))))),
					() -> assertEquals(2L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue()));
	}

	/**
	 * The badge sends no list of thread ids, so a user with more unread threads than a database's IN list takes
	 * (1,000 on Oracle) is counted all the same.
	 */
	@Test
	void theBadgeCountsMoreUnreadThreadsThanAnInListTakes() {
		String lock = lock();
		sql("insert into ADM_MessageThread (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, kind, title, aboutDeleted, createdTime, " +
				"lastMessageTime) select 'bulk-thread-' || x, 0, '" + lock + "', 'thread', '" + CUSTOMER + "', 'u', 'channel', 'Bulk', false, " +
				"current_timestamp, current_timestamp from system_range(1, 1201)");
		sql("insert into ADM_MessageThreadMember (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, threadId, userId, unreadCount, muted, " +
				"notifyAll) select 'bulk-member-' || x, 0, '" + lock + "', 'member', '" + CUSTOMER + "', 'u', 'bulk-thread-' || x, '" + alice.getId() +
				"', 2, false, false from system_range(1, 1201)");

		assertEquals(2_402L, as(alice, m -> Long.valueOf(m.countUnreadMessages(alice))).longValue());
	}

	/**
	 * Threads left out of a list for a member who cannot read their records do not cut the page short: it is filled
	 * from the threads after them, and {@code more} stays right.
	 */
	@Test
	void aPageOfThreadsIsFilledPastThreadsTheUserCannotRead() {
		List<String> readable = new ArrayList<>();
		for (int i = 0; i < 3; i++) {
			readable.add(channel(alice, "Readable " + i));
		}
		for (int i = 0; i < 4; i++) {
			Tag tag = tag(alice, "Hidden " + i);
			as(alice, m -> m.post(alice, null, reference(tag), "Mine", List.of(), null));
			sql("update ADM_Tag set bizUserId = '" + bob.getId() + "' where bizId = '" + tag.getBizId() + "'");
		}
		// the unreadable record threads are the most recent; whole seconds, as the service writes times
		CORE.getPersistence().newSQL("update ADM_MessageThread set lastMessageTime = :t where kind = 'channel'").putParameter("t", minutesAgo(5)).execute();
		CORE.getPersistence().evictAllCached();

		Map<String, Object> first = answer(as(alice, m -> m.threads(alice, null, null, null, 2)));
		List<Object> firstIds = itemIds(first);
		Object lastId = firstIds.get(1);
		Map<String, Object> second = answer(as(alice, m -> m.threads(alice, null, timeOf(first), (String) lastId, 2)));

		List<Object> listed = new ArrayList<>(firstIds);
		listed.addAll(itemIds(second));
		assertAll(() -> assertEquals(Boolean.TRUE, first.get("more")),
					() -> assertEquals(Boolean.FALSE, second.get("more")),
					() -> assertEquals(new java.util.HashSet<>(readable), new java.util.HashSet<>(listed)),
					() -> assertEquals(3, listed.size()));
	}

	/**
	 * A person mentioned into a record thread has read up to just before the message, so it is unread for them and the
	 * "new messages" line falls at it.
	 */
	@Test
	void aPersonMentionedIntoARecordThreadHasReadUpToJustBeforeTheMention() {
		Contact contact = contact("Acme");
		Map<String, Object> posted = answer(as(alice, m -> m.post(alice, null, reference(contact), "Hi @bobby", List.of(bob.getId()), null)));
		String threadId = threadIdOf(posted);
		String created = (String) ((Map<?, ?>) posted.get("message")).get("created");

		Object readUpTo = answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("readUpTo");

		assertEquals(java.time.Instant.parse(created).minusSeconds(1).toString(), readUpTo);
		assertEquals(1, unreadCount(threadId, bob));
	}

	/**
	 * A member made with a thread, or added by its owner, has read up to a second before they were made, so a message
	 * posted in that same second is unread for them: counted, after their "new messages" line, and uncounted when it is
	 * deleted.
	 */
	@Test
	void aMessageInTheSecondAMemberWasMadeIsUnreadForThem() {
		String directId = direct(alice, bob);
		String channelId = channel(alice, "Team", carol);
		User dave = person("david");
		as(alice, m -> m.changeMembers(alice, channelId, List.of(dave.getId()), List.of()));
		String inDirect = post(alice, directId, "Same second");
		String inChannel = post(alice, channelId, "Same second");
		// each message in the very second its reader became a member
		sql("update ADM_Message set createdTime = (select t.createdTime from ADM_MessageThread t where t.bizId = threadId) where bizId = '" + inDirect + "'");
		sql("update ADM_Message set createdTime = dateadd(second, 1, (select m.lastReadTime from ADM_MessageThreadMember m where m.threadId = '" + channelId +
				"' and m.userId = '" + dave.getId() + "')) where bizId = '" + inChannel + "'");

		assertAll(() -> assertBefore(bob, directId, inDirect),
					() -> assertBefore(carol, channelId, inChannel),
					() -> assertBefore(dave, channelId, inChannel),
					() -> assertEquals(1, unreadCount(directId, bob)),
					() -> assertEquals(Map.of(), answer(as(alice, m -> m.delete(alice, inDirect)))),
					() -> assertEquals(0, unreadCount(directId, bob), "a delete uncounts what was counted"));
	}

	/**
	 * A message of the second before a member was added was never counted for them, so deleting it leaves their
	 * counter as it is.
	 */
	@Test
	void aMessageFromBeforeAMemberWasAddedIsNeverUncountedForThem() {
		String channelId = channel(alice, "Team");
		String earlier = post(alice, channelId, "Before Carol");
		as(alice, m -> m.changeMembers(alice, channelId, List.of(carol.getId()), List.of()));
		sql("update ADM_Message set createdTime = (select m.lastReadTime from ADM_MessageThreadMember m where m.threadId = '" + channelId +
				"' and m.userId = '" + carol.getId() + "') where bizId = '" + earlier + "'");
		post(alice, channelId, "For Carol");

		assertEquals(Map.of(), answer(as(alice, m -> m.delete(alice, earlier))));

		assertEquals(1, unreadCount(channelId, carol), "only the message after she was added was counted");
	}

	/** Asserts that a message is after a member's "new messages" line: created after their read time. */
	private void assertBefore(User member, String threadId, String messageId) {
		Map<String, Object> page = answer(as(member, m -> m.messages(member, threadId, null, null, 30)));
		Object created = null;
		for (Object item : (List<?>) page.get("items")) {
			if (messageId.equals(((Map<?, ?>) item).get("id"))) {
				created = ((Map<?, ?>) item).get("created");
			}
		}
		assertNotNull(created, messageId);
		assertTrue(java.time.Instant.parse((String) page.get("readUpTo")).isBefore(java.time.Instant.parse((String) created)),
					member.getName() + " read up to " + page.get("readUpTo") + ", the message is at " + created);
	}

	@Test
	void aChannelIsNotHandedToAMemberWhoCanNoLongerBeChosen() {
		String threadId = channel(alice, "Team", bob);
		sql("update ADM_SecurityUserRole set roleName = '" + OTHER_ROLE + "' where parent_id = '" + bob.getId() + "'");
		// the eligibility check reads roles on a connection of its own
		commitNow();

		assertRefused(400, "That person cannot be added.", as(alice, m -> m.handOver(alice, threadId, bob.getId())));
	}

	/**
	 * A change of members judges only the people added: a member who has since become ineligible, named again in
	 * {@code add}, does not refuse the change, and is not added twice.
	 */
	@Test
	void aChangeOfMembersJudgesOnlyThePeopleAdded() {
		String threadId = channel(alice, "Team", bob);
		sql("update ADM_SecurityUserRole set roleName = '" + OTHER_ROLE + "' where parent_id = '" + bob.getId() + "'");
		// the eligibility check reads roles on a connection of its own
		commitNow();

		CockpitResult<Map<String, Object>> changed = as(alice, m -> m.changeMembers(alice, threadId, List.of(bob.getId(), carol.getId()), List.of()));

		assertAll(() -> assertEquals(Map.of(), answer(changed)),
					() -> assertEquals(Long.valueOf(3), answer(as(alice, m -> m.thread(alice, threadId))).get("members")));
	}

	/**
	 * A direct thread whose other person no longer exists is named after its kind, in the reader's language, in the
	 * list and in the thread, as the digest names it, rather than given no name.
	 */
	@Test
	void aDirectThreadWhoseOtherPersonIsGoneIsNamedAfterItsKind() {
		String threadId = direct(alice, bob);
		post(alice, threadId, "Are you there?");
		sql("delete from ADM_SecurityUserRole where parent_id = '" + bob.getId() + "'");
		sql("delete from ADM_SecurityUser where bizId = '" + bob.getId() + "'");

		Map<?, ?> listed = (Map<?, ?>) ((List<?>) answer(as(alice, m -> m.threads(alice, null, null, null, 30))).get("items")).get(0);

		assertAll(() -> assertEquals(threadId, listed.get("id")),
					() -> assertEquals("Direct message", listed.get("name")),
					() -> assertEquals("Direct message", answer(as(alice, m -> m.thread(alice, threadId))).get("name")));
	}

	/**
	 * The list reads the other member only of its direct threads, which are named after them, and not every member of
	 * every channel listed.
	 */
	@Test
	@SuppressWarnings("resource") // the persistence owns its session and the session factory
	void theListReadsTheOtherMemberOfDirectThreadsOnly() {
		String team = channel(alice, "Team", bob, carol);
		post(alice, team, "To the team");
		String talked = direct(alice, bob);
		post(alice, talked, "Hello");
		org.hibernate.stat.Statistics statistics = ((org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence) AbstractPersistence.get())
														.getSession().getSessionFactory().getStatistics();
		boolean enabled = statistics.isStatisticsEnabled();
		statistics.setStatisticsEnabled(true);
		statistics.clear();
		long otherMembersRead = 0L;
		List<Object> listed;
		try {
			listed = ids(as(alice, m -> m.threads(alice, null, null, null, 30)));
			for (String query : statistics.getQueries()) {
				if (query.startsWith("select bean.threadId, bean.userId from")) {
					otherMembersRead += statistics.getQueryStatistics(query).getExecutionRowCount();
				}
			}
		}
		finally {
			statistics.setStatisticsEnabled(enabled);
		}

		long rows = otherMembersRead;
		assertAll(() -> assertEquals(Set.of(team, talked), new java.util.HashSet<>(listed)),
					() -> assertEquals(1L, rows, "bob, of the direct thread; not bob and carol of the channel"));
	}

	@Test
	void aTextIsMeasuredInCharactersNotUtf16Units() {
		String threadId = direct(alice, bob);
		String emoji = new String(Character.toChars(0x1F600));

		assertAll(() -> assertEquals(200, as(alice, m -> m.post(alice, threadId, null, emoji.repeat(MessageLimits.MAX_TEXT_LENGTH), List.of(), null)).status()),
					() -> assertRefused(400, "A message can have at most 8000 characters.",
										as(alice, m -> m.post(alice, threadId, null, emoji.repeat(MessageLimits.MAX_TEXT_LENGTH + 1), List.of(), null))));
	}

	@Test
	void settingsThatChangeNothingPushNothing() {
		String threadId = channel(alice, "Team");

		assertEquals(List.of(), as(alice, m -> m.settings(alice, threadId, null, null)).pushes());
	}

	/**
	 * Another tab's delete of the same message, after its window, commits between this request's check and its insert:
	 * the unique constraint on the deletion makes this request answer as a second delete does, and the counters are
	 * lowered once.
	 */
	@Test
	void aConcurrentSecondDeleteChangesNothingMore() {
		String threadId = direct(alice, bob);
		String messageId = post(alice, threadId, "Twice");
		sql("update ADM_Message set createdTime = dateadd(minute, -16, current_timestamp) where bizId = '" + messageId + "'");
		sql("update ADM_MessageThreadMember set lastReadTime = dateadd(minute, -20, current_timestamp) where threadId = '" + threadId + "'");
		commitNow();
		ConcurrentInsert.arm("insert into ADM_MessageDeletion (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, messageId, threadId, " +
								"deletedByUserId, deletedTime) values ('" + UUID.randomUUID() + "', 0, '" + lock() + "', 'deletion', '" + CUSTOMER +
								"', 'u', '" + messageId + "', '" + threadId + "', '" + alice.getId() + "', current_timestamp)");
		sql("create trigger cockpit_test_concurrent_insert before insert on ADM_Uniqueness for each row call \"" + ConcurrentInsert.class.getName() + "\"");
		CockpitResult<Map<String, Object>> deleted;
		try {
			deleted = as(alice, m -> m.delete(alice, messageId));
		}
		finally {
			ConcurrentInsert.disarm();
			sql("drop trigger cockpit_test_concurrent_insert");
		}

		assertAll(() -> assertEquals(Map.of(), answer(deleted)),
					() -> assertEquals(List.of(), deleted.pushes()),
					() -> assertEquals(1L, deletionCount(messageId), "the other tab's"),
					() -> assertEquals(1, unreadCount(threadId, bob), "this request lowered nothing"));
	}

	@Test
	void aMemberJoinedAtTheSameMomentByAnotherRequestFailsTheUniqueConstraint() {
		Contact contact = contact("Acme");
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact), "Hi", List.of(), null))));
		commitNow();
		ConcurrentInsert.arm("insert into ADM_MessageThreadMember (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, threadId, userId, " +
								"unreadCount, muted, notifyAll) values ('" + UUID.randomUUID() + "', 0, '" + lock() + "', 'member', '" + CUSTOMER +
								"', 'u', '" + threadId + "', '" + bob.getId() + "', 0, false, false)");
		sql("create trigger cockpit_test_concurrent_insert before insert on ADM_Uniqueness for each row call \"" + ConcurrentInsert.class.getName() + "\"");
		try {
			assertThrows(UniqueConstraintViolationException.class, () -> as(bob, m -> m.join(bob, threadId)));
		}
		finally {
			ConcurrentInsert.disarm();
			CORE.getPersistence().rollback();
			CORE.getPersistence().begin();
			sql("drop trigger cockpit_test_concurrent_insert");
		}
		assertEquals(Boolean.TRUE, answer(as(bob, m -> m.thread(bob, threadId))).get("member"), "the other request's join stands");
	}

	@Test
	void aMemberWhoLosesReadAccessToARecordThatStillExistsGetsNothing() {
		Tag tag = tag(alice, "Shared");
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(tag), "Mine", List.of(), null))));
		assertEquals(200, as(alice, m -> m.thread(alice, threadId)).status());

		sql("update ADM_Tag set bizUserId = '" + bob.getId() + "' where bizId = '" + tag.getBizId() + "'");

		assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.thread(alice, threadId)));
	}

	@Test
	void aMentionOfSomeoneWhoCannotReadTheRecordIsDroppedAndAMentionedReaderBecomesAMember() {
		Tag tag = tag(alice, "Alice's");
		Contact contact = contact("Acme");

		Map<String, Object> onTag = answer(as(alice, m -> m.post(alice, null, reference(tag), "Hi", List.of(bob.getId()), null)));
		Map<String, Object> onContact = answer(as(alice, m -> m.post(alice, null, reference(contact), "Hi", List.of(bob.getId()), null)));
		String contactThreadId = threadIdOf(onContact);

		assertAll(() -> assertEquals(List.of(Map.of("id", bob.getId(), "name", "bobby Contact", "reason", "cannot_read")), onTag.get("dropped")),
					() -> assertEquals(List.of(), onContact.get("dropped")),
					() -> assertEquals(Boolean.TRUE, answer(as(bob, m -> m.thread(bob, contactThreadId))).get("member"), "made a member by the mention"),
					() -> assertEquals(Integer.valueOf(1), answer(as(bob, m -> m.thread(bob, contactThreadId))).get("unread")),
					() -> assertEquals(Notification.Kind.mention, onlyNotification(bob).getKind()));
	}

	@Test
	void aDeletedRecordsThreadIsReadByItsMembersOnlyAndItsBizKeyFollowsTheRecord() {
		Contact contact = contact("Acme");
		String threadId = threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact), "Hi", List.of(), null))));
		contact.setName("Acme Renamed");
		Contact renamed = CORE.getPersistence().save(contact);
		String renamedKey = renamed.getBizKey();
		assertEquals(renamedKey, answer(as(bob, m -> m.thread(bob, threadId))).get("name"), "refreshed when it is read");

		sql("delete from ADM_Contact where bizId = '" + contact.getBizId() + "'");
		CORE.getPersistence().evictAllCached();

		Map<String, Object> asMember = answer(as(alice, m -> m.thread(alice, threadId)));
		assertAll(() -> assertEquals(Boolean.TRUE, ((Map<?, ?>) asMember.get("about")).get("deleted")),
					() -> assertEquals(renamedKey, asMember.get("name")),
					() -> assertEquals(1, ((List<?>) answer(as(alice, m -> m.messages(alice, threadId, null, null, 30))).get("items")).size()),
					() -> assertRefused(404, NO_SUCH_THREAD, as(bob, m -> m.thread(bob, threadId))),
					() -> assertEquals(asMember.get("about"),
										((Map<?, ?>) ((List<?>) answer(as(alice, m -> m.threads(alice, null, null, null, 30))).get("items")).get(0)).get("about"),
										"the list shows the stored state"));
	}

	// ======== editing and deleting ========

	@Test
	void anEditInsideTheWindowReplacesTheTextAndTheNotificationsExcerpt() {
		String threadId = direct(alice, bob);
		String messageId = post(alice, threadId, "Helo");

		CockpitResult<Map<String, Object>> edited = as(alice, m -> m.edit(alice, messageId, "Hello"));

		assertAll(() -> assertEquals("Hello", answer(edited).get("text")),
					() -> assertNotNull(answer(edited).get("edited")),
					() -> assertEquals("Hello", onlyNotification(bob).getText()),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob), "activity " + idsOf(bob)), describe(edited.pushes())),
					() -> assertEquals("Hello", ((Map<?, ?>) ((List<?>) answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("items")).get(0)).get("text")));
	}

	@Test
	void onlyTheAuthorEditsAndOnlyInsideTheWindow() {
		String threadId = direct(alice, bob);
		String old = post(alice, threadId, "Old");
		String exported = post(alice, threadId, "Exported");
		String young = post(alice, threadId, "Young");
		sql("update ADM_Message set createdTime = dateadd(minute, -16, current_timestamp) where bizId = '" + old + "'");
		sql("update ADM_Message set archiveTimestamp = current_timestamp where bizId = '" + exported + "'");

		assertAll(() -> assertRefused(403, "Only the author can change a message.", as(bob, m -> m.edit(bob, young, "Mine now"))),
					() -> assertRefused(409, "A message can be changed for 15 minutes only.", as(alice, m -> m.edit(alice, old, "Too late"))),
					() -> assertRefused(409, "A message can be changed for 15 minutes only.", as(alice, m -> m.edit(alice, exported, "Too late"))),
					() -> assertRefused(400, "Write something before you send.", as(alice, m -> m.edit(alice, young, " "))),
					() -> assertRefused(404, "That message was not found.", as(carol, m -> m.edit(carol, young, "Not mine"))),
					() -> assertRefused(404, "That message was not found.", as(alice, m -> m.edit(alice, UUID.randomUUID().toString(), "None"))),
					() -> assertEquals("Young", Objects.requireNonNull(DefaultMessageStore.find(CUSTOMER, young, alice.getId())).text()));
	}

	@Test
	void aDeleteInsideTheWindowRemovesTheMessageItsNotificationsAndItsCount() {
		String threadId = direct(alice, bob);
		String messageId = post(alice, threadId, "Oops");
		assertEquals(1, unreadCount(threadId, bob));

		CockpitResult<Map<String, Object>> deleted = as(alice, m -> m.delete(alice, messageId));

		assertAll(() -> assertEquals(Map.of(), answer(deleted)),
					() -> assertEquals(List.of(pushOf(threadId, alice, bob), "activity " + idsOf(bob)), describe(deleted.pushes())),
					() -> assertEquals(0L, messageCount(threadId)),
					() -> assertEquals(0L, notificationCount(bob)),
					() -> assertEquals(0, unreadCount(threadId, bob)),
					() -> assertEquals(0L, deletionCount(messageId), "nothing to hide"));
	}

	@Test
	void aDeleteAfterTheWindowHidesTheMessageFromMembersAndKeepsItsContent() {
		String threadId = channel(alice, "Team", bob);
		RecordReference link = reference(contact("Acme"));
		String messageId = answerId(as(alice, m -> m.post(alice, threadId, null, "Secret @bob", List.of(bob.getId()), link)));
		// posted 16 minutes ago, while Bob had read up to 20 minutes ago
		sql("update ADM_Message set createdTime = dateadd(minute, -16, current_timestamp) where bizId = '" + messageId + "'");
		sql("update ADM_MessageThreadMember set lastReadTime = dateadd(minute, -20, current_timestamp) where threadId = '" + threadId + "'");

		CockpitResult<Map<String, Object>> deleted = as(alice, m -> m.delete(alice, messageId));
		CockpitResult<Map<String, Object>> again = as(alice, m -> m.delete(alice, messageId));

		Map<?, ?> read = (Map<?, ?>) ((List<?>) answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("items")).get(0);
		Map<?, ?> readByAuthor = (Map<?, ?>) ((List<?>) answer(as(alice, m -> m.messages(alice, threadId, null, null, 30))).get("items")).get(0);
		assertAll(() -> assertEquals(Map.of(), answer(deleted)),
					() -> assertEquals(1L, messageCount(threadId), "the row is kept"),
					() -> assertEquals(1L, deletionCount(messageId)),
					() -> assertEquals(Map.of(), answer(again)),
					() -> assertEquals(List.of(), again.pushes(), "deleting it again changes nothing"),
					() -> assertEquals(1L, deletionCount(messageId)),
					() -> assertEquals(Boolean.TRUE, read.get("deleted")),
					() -> assertNull(read.get("text"), "a member never receives the text of a deleted message"),
					() -> assertEquals(List.of(), read.get("mentions")),
					() -> assertNull(read.get("about")),
					() -> assertNull(readByAuthor.get("text")),
					() -> assertNull(readByAuthor.get("editableUntil")),
					() -> assertEquals(0L, notificationCount(bob)),
					() -> assertEquals(0, unreadCount(threadId, bob)),
					() -> assertRefused(403, "Only the author can change a message.", as(bob, m -> m.delete(bob, messageId))),
					() -> assertRefused(404, "That message was not found.", as(alice, m -> m.edit(alice, messageId, "Back"))));
	}

	// ======== reading ========

	@Test
	void aThreadReadsNewestFirstWithNamesAsTheyAreNowAndTheReadMarkAsItStands() {
		String threadId = channel(alice, "Team", bob, carol);
		as(bob, m -> m.markRead(bob, threadId));
		Map<String, Object> bobRead = answer(as(bob, m -> m.messages(bob, threadId, null, null, 30)));
		String first = post(alice, threadId, "One");
		sql("update ADM_Message set createdTime = dateadd(minute, -1, current_timestamp) where bizId = '" + first + "'");
		String second = post(carol, threadId, "Two");
		sql("update ADM_Contact set name = 'Carol Renamed' where bizId = (select contact_id from ADM_SecurityUser where bizId = '" + carol.getId() + "')");

		Map<String, Object> page = answer(as(bob, m -> m.messages(bob, threadId, null, null, 1)));
		Map<String, Object> next = answer(as(bob, m -> m.messages(bob, threadId, timestampOf(page), second, 1)));

		Map<?, ?> newest = (Map<?, ?>) ((List<?>) page.get("items")).get(0);
		assertAll(() -> assertEquals("[items, more, readUpTo]", page.keySet().toString()),
					() -> assertEquals(second, newest.get("id")),
					() -> assertEquals(Map.of("id", carol.getId(), "name", "Carol Renamed"), newest.get("author")),
					() -> assertNull(newest.get("editableUntil"), "not the reader's own"),
					() -> assertEquals(Boolean.TRUE, page.get("more")),
					() -> assertEquals(bobRead.get("readUpTo"), page.get("readUpTo"), "pure: reading marks nothing read"),
					() -> assertEquals(List.of(first), itemIds(next)),
					() -> assertEquals(Boolean.FALSE, next.get("more")),
					() -> assertEquals(Integer.valueOf(2), answer(as(bob, m -> m.thread(bob, threadId))).get("unread")));
	}

	@Test
	void markingAThreadReadZeroesTheCounterAndReadsItsNotificationsOnly() {
		String threadId = direct(alice, bob);
		String otherId = direct(carol, bob);
		post(alice, threadId, "One");
		post(carol, otherId, "Two");

		CockpitResult<Map<String, Object>> read = as(bob, m -> m.markRead(bob, threadId));

		assertAll(() -> assertEquals(Map.of(), answer(read)),
					() -> assertEquals(List.of(pushOf(threadId, bob), "activity " + idsOf(bob)), describe(read.pushes())),
					() -> assertEquals(0, unreadCount(threadId, bob)),
					() -> assertEquals(1, unreadCount(otherId, bob)),
					() -> assertEquals(1L, unreadNotificationCount(bob), "the other thread's notification is still unread"),
					() -> assertNotNull(answer(as(bob, m -> m.messages(bob, threadId, null, null, 30))).get("readUpTo")),
					() -> assertEquals(1L, as(bob, m -> Long.valueOf(m.countUnreadMessages(bob))).longValue()));
	}

	@Test
	void anotherCustomersThreadIsNotFound() {
		String threadId = channel(alice, "Team");
		sql("update ADM_MessageThread set bizCustomer = 'test2' where bizId = '" + threadId + "'");
		sql("update ADM_MessageThreadMember set bizCustomer = 'test2' where threadId = '" + threadId + "'");
		try {
			assertAll(() -> assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.thread(alice, threadId))),
						() -> assertRefused(404, NO_SUCH_THREAD, as(alice, m -> m.messages(alice, threadId, null, null, 30))),
						() -> assertEquals(List.of(), ids(as(alice, m -> m.threads(alice, null, null, null, 30)))));
		}
		finally {
			sql("delete from ADM_MessageThreadMember where threadId = '" + threadId + "'");
			sql("delete from ADM_MessageThread where bizId = '" + threadId + "'");
		}
	}

	// ======== the digest preference ========

	@Test
	void theDigestIsOnUntilTheUserTurnsItOffWhichBumpsTheirVersion() {
		Number version = CORE.getPersistence().newSQL("select bizVersion from ADM_SecurityUser where bizId = :id")
										.putParameter("id", alice.getId(), false).scalarResult(Number.class);

		Map<String, Object> before = answer(as(alice, m -> m.preferences(alice)));
		Map<String, Object> off = answer(as(alice, m -> m.changePreferences(alice, false)));
		Map<String, Object> read = answer(as(alice, m -> m.preferences(alice)));

		Number after = CORE.getPersistence().newSQL("select bizVersion from ADM_SecurityUser where bizId = :id")
										.putParameter("id", alice.getId(), false).scalarResult(Number.class);
		assertAll(() -> assertEquals(Map.of("digest", Boolean.TRUE), before),
					() -> assertEquals(Map.of("digest", Boolean.FALSE), off),
					() -> assertEquals(Map.of("digest", Boolean.FALSE), read),
					() -> assertEquals(Objects.requireNonNull(version).intValue() + 1, Objects.requireNonNull(after).intValue()),
					() -> assertEquals(Map.of("digest", Boolean.TRUE), answer(as(alice, m -> m.changePreferences(alice, true)))));
	}

	// ======== two first posts at once ========

	/**
	 * The other person's first post commits between this request's look for the direct thread and its insert: the
	 * unique constraint makes this request fail, and the servlet answers 409 (CockpitMessagesServletH2Test).
	 */
	@Test
	void aDirectThreadMadeMeanwhileByTheOtherPersonFailsTheUniqueConstraint() {
		String directKey = (alice.getId().compareTo(bob.getId()) < 0) ? (alice.getId() + ':' + bob.getId()) : (bob.getId() + ':' + alice.getId());
		ConcurrentThread.arm("'" + directKey + "', null, null, null");
		sql("create trigger cockpit_test_concurrent_thread before insert on ADM_Uniqueness for each row call \"" + ConcurrentThread.class.getName() + "\"");
		try {
			assertThrows(UniqueConstraintViolationException.class, () -> as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(bob.getId()))));
		}
		finally {
			ConcurrentThread.disarm();
			CORE.getPersistence().rollback();
			CORE.getPersistence().begin();
			sql("drop trigger cockpit_test_concurrent_thread");
		}
		// trying again finds the first one's thread
		assertEquals(ConcurrentThread.id, answer(as(alice, m -> m.createThread(alice, Kind.direct, null, List.of(bob.getId())))).get("id"));
	}

	@Test
	void aRecordThreadMadeMeanwhileByAnotherFirstPostFailsTheUniqueConstraint() {
		Contact contact = contact("Acme");
		commitNow();
		ConcurrentThread.arm("null, 'admin', 'Contact', '" + contact.getBizId() + "'");
		sql("create trigger cockpit_test_concurrent_thread before insert on ADM_Uniqueness for each row call \"" + ConcurrentThread.class.getName() + "\"");
		try {
			assertThrows(UniqueConstraintViolationException.class, () -> as(alice, m -> m.post(alice, null, reference(contact), "First!", List.of(), null)));
		}
		finally {
			ConcurrentThread.disarm();
			CORE.getPersistence().rollback();
			CORE.getPersistence().begin();
			sql("drop trigger cockpit_test_concurrent_thread");
		}
		assertEquals(ConcurrentThread.id, threadIdOf(answer(as(alice, m -> m.post(alice, null, reference(contact), "Second", List.of(), null)))));
	}

	// ======== two posts at once ========

	/**
	 * Two posts to one channel at once, from two connections: the second post runs and commits on a thread and
	 * persistence of its own while the first is between its message's insert and its counting. Each other member's
	 * counter ends exactly 2 higher, because a post counts by an update that adds 1 to the row as it is then, never by a
	 * value read before.
	 */
	@Test
	void twoPostsAtOnceEachCountForEveryOtherMember() {
		User dave = person("davey");
		String threadId = channel(alice, "Busy", bob, carol, dave);
		commitNow();
		ConcurrentPost.arm(carol, threadId);
		sql("create trigger cockpit_test_concurrent_post before insert on ADM_Message for each row call \"" + ConcurrentPost.class.getName() + "\"");
		try {
			post(alice, threadId, "First, but slower");
		}
		finally {
			ConcurrentPost.disarm();
			sql("drop trigger cockpit_test_concurrent_post");
		}

		assertAll(() -> assertNull(ConcurrentPost.failure, String.valueOf(ConcurrentPost.failure)),
					() -> assertEquals(2L, messageCount(threadId), "both posts made it"),
					() -> assertEquals(2, unreadCount(threadId, bob)),
					() -> assertEquals(2, unreadCount(threadId, dave)),
					() -> assertEquals(0, unreadCount(threadId, alice), "alice posted last, which marks her read"));
	}

	/**
	 * An H2 trigger that, at this request's message insert, makes another post to a thread and commits it, on a thread
	 * and persistence of its own, as a concurrent request would, and waits for it.
	 */
	public static final class ConcurrentPost implements org.h2.api.Trigger {
		private static volatile User author;
		private static volatile String threadId;
		/** What the other post threw, if anything. */
		static volatile Throwable failure;

		/** Makes the next message insert post as this author to this thread first. */
		static void arm(User user, String thread) {
			author = user;
			threadId = thread;
			failure = null;
		}

		static void disarm() {
			author = null;
		}

		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			User user = author;
			if (user == null) {
				return;
			}
			author = null;
			Thread other = new Thread(() -> {
				AbstractPersistence persistence = AbstractPersistence.get();
				try {
					persistence.setUser(user);
					persistence.begin();
					new DefaultCockpit().messages().post(user, threadId, null, "Second, but quicker", List.of(), null);
				}
				catch (Throwable t) {
					failure = t;
					persistence.setRollbackOnly();
				}
				finally {
					persistence.commit(true);
				}
			});
			other.start();
			try {
				// the other post's commit, which must not wait on this transaction
				other.join(TimeUnit.SECONDS.toMillis(30));
			}
			catch (InterruptedException e) {
				Thread.currentThread().interrupt();
				throw new java.sql.SQLException(e);
			}
			if (other.isAlive()) {
				failure = new IllegalStateException("The other post waited on this one");
			}
		}
	}

	/**
	 * An H2 trigger that, at this request's first uniqueness insert, commits a thread on a connection of its own, as a
	 * concurrent first post would: a direct thread with the key, or a record thread of the record, given to
	 * {@link #arm(String)}.
	 */
	public static final class ConcurrentThread implements org.h2.api.Trigger {
		private static volatile String values;
		/** The id of the thread the trigger made. */
		static volatile String id;

		/**
		 * Makes the next uniqueness insert commit a thread with these values of directKey, aboutModuleName,
		 * aboutDocumentName and aboutBizId, as SQL literals.
		 */
		static void arm(String directKeyAndAbout) {
			values = directKeyAndAbout;
			id = UUID.randomUUID().toString();
		}

		static void disarm() {
			values = null;
		}

		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			String fields = values;
			if (fields != null) {
				values = null;
				String kind = fields.startsWith("null") ? "record" : "direct";
				try (java.sql.Connection other = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
						java.sql.Statement statement = other.createStatement()) {
					statement.executeUpdate("insert into ADM_MessageThread (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, kind, directKey, " +
												"aboutModuleName, aboutDocumentName, aboutBizId, aboutDeleted, createdTime, lastMessageTime) values ('" + id +
												"', 0, '" + lock() + "', 'thread', '" + CUSTOMER + "', 'u', '" + kind + "', " + fields +
												", false, current_timestamp, current_timestamp)");
				}
			}
		}
	}

	/**
	 * An H2 trigger that, at this request's first uniqueness insert, runs one statement given to {@link #arm(String)}
	 * on a connection of its own and commits it, as a concurrent request would.
	 */
	public static final class ConcurrentInsert implements org.h2.api.Trigger {
		private static volatile String statement;

		/** Makes the next uniqueness insert run and commit this statement. */
		static void arm(String sql) {
			statement = sql;
		}

		static void disarm() {
			statement = null;
		}

		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			String sql = statement;
			if (sql != null) {
				statement = null;
				try (java.sql.Connection other = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
						java.sql.Statement insert = other.createStatement()) {
					insert.executeUpdate(sql);
				}
			}
		}
	}

	// ======== support ========

	/**
	 * Calls the messaging service as a user, as the servlet does: with the user on the thread's persistence.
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

	private String direct(User from, User to) {
		return (String) answer(as(from, m -> m.createThread(from, Kind.direct, null, List.of(to.getId())))).get("id");
	}

	private String channel(User owner, String title, User... members) {
		List<String> ids = new ArrayList<>(members.length);
		for (User member : members) {
			ids.add(member.getId());
		}
		return (String) answer(as(owner, m -> m.createThread(owner, Kind.channel, title, ids))).get("id");
	}

	/** Posts a message and returns its id. */
	private String post(User author, String threadId, String text) {
		return answerId(as(author, m -> m.post(author, threadId, null, text, List.of(), null)));
	}

	private static String answerId(CockpitResult<Map<String, Object>> posted) {
		return (String) ((Map<?, ?>) answer(posted).get("message")).get("id");
	}

	private static String threadIdOf(Map<String, Object> posted) {
		return (String) ((Map<?, ?>) posted.get("thread")).get("id");
	}

	private static Map<String, Object> answer(CockpitResult<Map<String, Object>> result) {
		assertEquals(200, result.status(), result.error());
		return Objects.requireNonNull(result.answer());
	}

	private static List<Object> ids(CockpitResult<Map<String, Object>> listed) {
		return itemIds(answer(listed));
	}

	private static List<Object> itemIds(Map<String, Object> page) {
		List<Object> result = new ArrayList<>();
		for (Object item : (List<?>) page.get("items")) {
			result.add(((Map<?, ?>) item).get("id"));
		}
		return result;
	}

	/** The last time of a page of threads' last item. */
	private static Timestamp timeOf(Map<String, Object> page) {
		List<?> items = (List<?>) page.get("items");
		return new Timestamp(java.time.Instant.parse((String) ((Map<?, ?>) items.get(items.size() - 1)).get("last")).toEpochMilli());
	}

	/** The created time of a page's last item. */
	private static Timestamp timestampOf(Map<String, Object> page) {
		List<?> items = (List<?>) page.get("items");
		return new Timestamp(java.time.Instant.parse((String) ((Map<?, ?>) items.get(items.size() - 1)).get("created")).toEpochMilli());
	}

	private static void assertRefused(int status, String error, CockpitResult<Map<String, Object>> result) {
		assertEquals(status, result.status(), result.error());
		assertEquals(error, result.error());
		assertNull(result.answer());
		assertEquals(List.of(), result.pushes());
	}

	private static Map<String, Object> dropped(User user, String name, String reason) {
		Map<String, Object> result = new java.util.LinkedHashMap<>();
		result.put("id", user.getId());
		result.put("name", name);
		result.put("reason", reason);
		return result;
	}

	/** Describes pushes as "messages thread users" and "activity users", the users sorted. */
	private static List<String> describe(List<PushMessage> pushes) {
		List<String> result = new ArrayList<>(pushes.size());
		for (PushMessage push : pushes) {
			Map<String, Object> item = push.getItems().get(0);
			Object thread = item.get("thread");
			result.add(item.get("what") + ((thread == null) ? "" : (" " + thread)) + ' ' + new TreeSet<>(push.getUserIds()));
		}
		return result;
	}

	private static String pushOf(Object threadId, User... users) {
		return InternalCockpit.MESSAGES_CHANGED + ' ' + threadId + ' ' + idsOf(users);
	}

	private static String idsOf(User... users) {
		Set<String> result = new TreeSet<>();
		for (User user : users) {
			result.add(user.getId());
		}
		return result.toString();
	}

	private static Notification onlyNotification(User recipient) {
		// as the harness's super user, from the database: the service changes notifications by update statements
		CORE.getPersistence().evictAllCached();
		List<Notification> result = CORE.getPersistence().newBizQL("select bean from {admin.Notification} as bean where bean.recipientUserId = :id")
															.putParameter("id", recipient.getId())
															.beanResults();
		assertEquals(1, result.size(), "one notification for " + recipient.getName());
		return result.get(0);
	}

	private static long notificationCount(User recipient) {
		return count("select count(*) from ADM_Notification where recipientUserId = '" + recipient.getId() + "'");
	}

	private static long unreadNotificationCount(User recipient) {
		return count("select count(*) from ADM_Notification where readTime is null and recipientUserId = '" + recipient.getId() + "'");
	}

	private static long messageCount(String threadId) {
		return count("select count(*) from ADM_Message where threadId = '" + threadId + "'");
	}

	private static long deletionCount(String messageId) {
		return count("select count(*) from ADM_MessageDeletion where messageId = '" + messageId + "'");
	}

	private static int unreadCount(String threadId, User member) {
		return (int) count("select unreadCount from ADM_MessageThreadMember where threadId = '" + threadId + "' and userId = '" + member.getId() + "'");
	}

	private static long count(String sql) {
		Number result = CORE.getPersistence().newSQL(sql).scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/** Runs SQL in the test's transaction and empties the session, so that later reads see the change. */
	private static void sql(String statement) {
		Persistence p = CORE.getPersistence();
		p.newSQL(statement).execute();
		p.evictAllCached();
	}

	/** Commits what the test made, so that another connection sees it. */
	private static void commitNow() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/** A valid bizLock for a row inserted by SQL. */
	static String lock() {
		return new org.skyve.domain.types.OptimisticLock("u", new java.util.Date()).toString();
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - (minutes * 60_000L));
	}

	private static RecordReference reference(org.skyve.domain.Bean bean) {
		return new RecordReference(bean.getBizModule(), bean.getBizDocument(), bean.getBizId());
	}

	private static Contact contact(String name) {
		Contact result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		result.setName(name);
		return CORE.getPersistence().save(result);
	}

	/** A tag, which only its owner reads (BasicUser has Tag in user scope). */
	private static Tag tag(User owner, String name) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setName(name + ' ' + UUID.randomUUID());
		result.setBizUserId(owner.getId());
		return CORE.getPersistence().save(result);
	}

	private static DataGroup dataGroup(String name) {
		DataGroup result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
		result.setName(name);
		return CORE.getPersistence().save(result);
	}

	/** A person who can use the cockpit, in no data group. */
	private User person(String name) {
		return person(name, null, COCKPIT_ROLE);
	}

	/** A person committed as a security user with one role, resolved as the eligibility check resolves them. */
	private User person(String name, DataGroup group, String roleName) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(name);
		Objects.requireNonNull(user.getContact()).setName(name + " Contact");
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(group);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		user.addRolesElement(role);
		user = CORE.getPersistence().save(user);
		String id = user.getBizId();
		commitNow();
		User result = Objects.requireNonNull(new CockpitEligibility(CUSTOMER).recipient(id), name);
		// a real user with their own roles, never a super user, whose scopes would hide a scope that leaked
		assertFalse(result instanceof org.skyve.impl.metadata.user.SuperUser, name);
		return result;
	}

	/** A security user with a role that is not a cockpit role, who is not an eligible recipient. */
	private static User securityUser(String name, DataGroup group, String roleName) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(name);
		Objects.requireNonNull(user.getContact()).setName(name + " Contact");
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(group);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		user.addRolesElement(role);
		user = CORE.getPersistence().save(user);
		commitNow();
		org.skyve.impl.metadata.user.UserImpl result = new org.skyve.impl.metadata.user.UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(user.getBizId());
		return result;
	}
}
