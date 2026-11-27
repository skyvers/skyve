package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.impl.cockpit.CockpitMessages.RecordReference;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.GroupRole;
import modules.admin.domain.Tag;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests the user directory, {@link CockpitMessages#users} (plan decisions 23 and 48), over security users committed to
 * H2: who is in it (eligible recipients of the customer, in the caller's data group, the caller left out), the match
 * on name and user name from one character, the limit of {@link MessageLimits#MENTION_LIST_SIZE} counted after the
 * cockpit-role test, and the judgement of each entry against a channel, a record thread, a record with no thread and a
 * direct thread.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitUserDirectoryH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String OTHER_ROLE = "admin.ContactViewer";

	private final CockpitMessages messages = new DefaultCockpit().messages();
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private User superUser;
	private User caller;

	@BeforeEach
	void switchTheCockpitOn() {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		caller = resolve(user("caller", "Zed Caller", COCKPIT_ROLE, null));
	}

	@AfterEach
	void switchTheCockpitOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
	}

	@Test
	void theDirectoryMatchesNameOrUserNameFromOneCharacterByNameLeavingOutTheCaller() {
		String anna = user("anna1", "Anna Zebra", COCKPIT_ROLE, null);
		String bert = user("zorro", "Bert Smith", COCKPIT_ROLE, null);
		user("cindy", "Cindy Jones", COCKPIT_ROLE, null);

		assertAll(() -> assertEquals(List.of(entry(anna, "Anna Zebra"), entry(bert, "Bert Smith")), users("Z"),
										"by name, the contact's or the user name's; not the caller, who is Zed Caller"),
					() -> assertEquals(List.of(entry(anna, "Anna Zebra")), users("anna1")),
					() -> assertEquals(List.of(), users(" ")),
					() -> assertEquals(List.of(), users(null)));
	}

	@Test
	void aCockpitRoleThroughAGroupCountsAndNoneKeepsAPersonOutEvenWhenTheySortFirst() {
		user("aaron", "Qq Aaron", OTHER_ROLE, null);
		String grouped = groupedUser("bella", "Qq Bella");
		List<String> expected = new ArrayList<>();
		expected.add(grouped);
		for (int i = 0; i < MessageLimits.MENTION_LIST_SIZE; i++) {
			expected.add(user("perso" + i, "Qq Person " + i, COCKPIT_ROLE, null));
		}

		assertEquals(expected.subList(0, MessageLimits.MENTION_LIST_SIZE), ids(users("q")),
						"the first 8 who qualify: the one without a cockpit role is not counted");
	}

	/**
	 * A cockpit role that a person holds through one of the customer's own roles counts: the customer role is stored
	 * by its name alone, and the directory's query knows which customer roles include a cockpit role.
	 */
	@Test
	void aCockpitRoleThroughACustomerRoleCounts() throws ReflectiveOperationException {
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		String customerRoleName = "Messenger" + System.nanoTime();
		String viewerRoleName = "Viewer" + System.nanoTime();
		customer.putRole(CockpitDigestH2Test.customerRole(customerRoleName, COCKPIT_ROLE));
		customer.putRole(CockpitDigestH2Test.customerRole(viewerRoleName, OTHER_ROLE));
		try {
			String messenger = user("messe", "Mo Messenger", customerRoleName, null);
			user("other", "Mo Other", OTHER_ROLE, null);
			user("viewe", "Mo Viewer", viewerRoleName, null);

			assertEquals(List.of(messenger), ids(users("mo")), "a customer role without a cockpit role does not count");
		}
		finally {
			CockpitDigestH2Test.removeCustomerRole(customer, customerRoleName);
			CockpitDigestH2Test.removeCustomerRole(customer, viewerRoleName);
		}
	}

	@Test
	void inactiveUsersAndThePublicUserAreNotInTheDirectory() {
		String active = user("activ", "Pat Active", COCKPIT_ROLE, null);
		UserExtension inactive = securityUser("inact", "Pat Inactive", COCKPIT_ROLE, null);
		inactive.setInactive(Boolean.TRUE);
		commit(inactive);
		String publicUser = user("pub" + System.nanoTime(), "Pat Public", COCKPIT_ROLE, null);
		makePublicUser(publicUser);

		assertEquals(List.of(active), ids(users("pat")));
	}

	@Test
	void aCallerInADataGroupFindsOnlyItsMembersAndOneInNoneFindsAnyone() {
		DataGroup groupA = dataGroup("A");
		DataGroup groupB = dataGroup("B");
		User inA = resolve(user("inaaa", "Kim A", COCKPIT_ROLE, groupA));
		String otherInA = user("inab1", "Kim A2", COCKPIT_ROLE, groupA);
		String inB = user("inbbb", "Kim B", COCKPIT_ROLE, groupB);
		String inNone = user("innon", "Kim None", COCKPIT_ROLE, null);

		assertAll(() -> assertEquals(List.of(otherInA), ids(as(inA, m -> answer(m.users(inA, "kim", null, null))).get("items"))),
					() -> assertEquals(List.of(inA.getId(), otherInA, inB, inNone), ids(users("kim"))));
	}

	@Test
	void aCustomerWithNoCockpitRolesHasNobodyInTheDirectory() {
		user("rolel", "Ray Roleless", COCKPIT_ROLE, null);
		cockpitRoles.remove(COCKPIT_ROLE);
		try {
			assertEquals(List.of(), users("ray"));
		}
		finally {
			cockpitRoles.add(COCKPIT_ROLE);
		}
	}

	@Test
	void aLikeWildcardIsMatchedAsTyped() {
		String percent = user("perc1", "Ned 100%", COCKPIT_ROLE, null);
		user("perc2", "Ned 1000", COCKPIT_ROLE, null);

		assertEquals(List.of(percent), ids(users("0%")));
	}

	@Test
	void eachEntryIsJudgedAgainstTheContext() {
		String member = user("membr", "Lee Member", COCKPIT_ROLE, null);
		String outsider = user("outsi", "Lee Outsider", COCKPIT_ROLE, null);
		User reader = resolve(user("reade", "Lee Reader", COCKPIT_ROLE, null));
		String channelId = (String) answer(as(caller, m -> m.createThread(caller, Kind.channel, "Team", List.of(member)))).get("id");
		String directId = (String) answer(as(caller, m -> m.createThread(caller, Kind.direct, null, List.of(member)))).get("id");
		Tag tag = tag(caller);
		RecordReference about = new RecordReference(tag.getBizModule(), tag.getBizDocument(), tag.getBizId());
		String recordThreadId = threadIdOf(answer(as(caller, m -> m.post(caller, null, about, "Mine", List.of(), null))));

		assertAll(() -> assertEquals(List.of(judged(member, "Lee Member", true, null), judged(outsider, "Lee Outsider", false, "not_member"),
												judged(reader.getId(), "Lee Reader", false, "not_member")),
										as(caller, m -> answer(m.users(caller, "lee", channelId, null))).get("items")),
					() -> assertEquals(List.of(judged(member, "Lee Member", false, null), judged(outsider, "Lee Outsider", false, null),
												judged(reader.getId(), "Lee Reader", false, null)),
										as(caller, m -> answer(m.users(caller, "lee", directId, null))).get("items"), "a mention adds no one in a direct thread"),
					() -> assertEquals(List.of(judged(member, "Lee Member", false, "cannot_read"), judged(outsider, "Lee Outsider", false, "cannot_read"),
												judged(reader.getId(), "Lee Reader", false, "cannot_read")),
										as(caller, m -> answer(m.users(caller, "lee", recordThreadId, null))).get("items"), "only the caller reads their tag"),
					() -> assertEquals(List.of(judged(member, "Lee Member", true, null), judged(outsider, "Lee Outsider", true, null),
												judged(reader.getId(), "Lee Reader", true, null)),
										as(caller, m -> answer(m.users(caller, "lee", null, null))).get("items"), "nobody is judged without a context"),
					() -> assertEquals(404, as(reader, m -> m.users(reader, "lee", recordThreadId, null)).status()),
					() -> assertEquals(404, as(reader, m -> m.users(reader, "lee", UUID.randomUUID().toString(), null)).status()),
					() -> assertEquals(400, as(caller, m -> m.users(caller, "lee", channelId, about)).status()));
	}

	@Test
	void aRecordWithNoThreadYetIsJudgedWithoutMakingOne() {
		String colleague = user("colle", "Mo Colleague", COCKPIT_ROLE, null);
		Tag tag = tag(caller);
		RecordReference about = new RecordReference(tag.getBizModule(), tag.getBizDocument(), tag.getBizId());

		Map<String, Object> result = as(caller, m -> answer(m.users(caller, "mo", null, about)));

		assertAll(() -> assertEquals(List.of(judged(colleague, "Mo Colleague", false, "cannot_read")), result.get("items")),
					() -> assertNull(as(caller, m -> answer(m.recordThread(caller, about))).get("thread"), "no thread was made"));
	}

	private List<Map<String, Object>> users(String q) {
		@SuppressWarnings("unchecked")
		List<Map<String, Object>> result = (List<Map<String, Object>>) as(caller, m -> answer(m.users(caller, q, null, null))).get("items");
		return result;
	}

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

	private static Map<String, Object> answer(CockpitResult<Map<String, Object>> result) {
		assertEquals(200, result.status(), result.error());
		return Objects.requireNonNull(result.answer());
	}

	private static String threadIdOf(Map<String, Object> posted) {
		return (String) ((Map<?, ?>) posted.get("thread")).get("id");
	}

	private static List<Object> ids(List<Map<String, Object>> items) {
		List<Object> result = new ArrayList<>(items.size());
		for (Map<String, Object> item : items) {
			result.add(item.get("id"));
		}
		return result;
	}

	private static List<Object> ids(Object items) {
		List<Object> result = new ArrayList<>();
		for (Object item : (List<?>) items) {
			result.add(((Map<?, ?>) item).get("id"));
		}
		return result;
	}

	private static Map<String, Object> entry(String id, String name) {
		return judged(id, name, true, null);
	}

	private static Map<String, Object> judged(String id, String name, boolean canMention, String reason) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("id", id);
		result.put("name", name);
		result.put("canMention", Boolean.valueOf(canMention));
		result.put("reason", reason);
		return result;
	}

	/** Commits a security user with one role and returns their id. */
	private static String user(String userName, String contactName, String roleName, DataGroup group) {
		return commit(securityUser(userName, contactName, roleName, group)).getBizId();
	}

	private static UserExtension securityUser(String userName, String contactName, String roleName, DataGroup group) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		Objects.requireNonNull(result.getContact()).setName(contactName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(group);
		result.getGroups().clear();
		result.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		result.addRolesElement(role);
		return result;
	}

	/** Commits a security user whose only cockpit role comes through a group, and returns their id. */
	private static String groupedUser(String userName, String contactName) {
		GroupExtension group = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.GROUP);
		group.setName("Cockpit " + UUID.randomUUID().toString().substring(0, 20));
		group.getRoles().clear();
		GroupRole role = GroupRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		group.addRolesElement(role);
		group = CORE.getPersistence().save(group);
		UserExtension result = securityUser(userName, contactName, OTHER_ROLE, null);
		result.addGroupsElement(group);
		return commit(result).getBizId();
	}

	private static User resolve(String userId) {
		User result = Objects.requireNonNull(new CockpitEligibility(CUSTOMER).recipient(userId));
		// a real user with their own roles, never a super user, whose scopes would hide a scope that leaked
		assertFalse(result instanceof org.skyve.impl.metadata.user.SuperUser, userId);
		return result;
	}

	/** Makes the user the customer's public user, committed so that the repository's own connection sees it. */
	private static void makePublicUser(String userId) {
		UserExtension publicUser = CORE.getPersistence().retrieve(AdminDocument.USER, userId);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		// saving the new configuration tells the repository its public user's name, though an earlier lookup (the
		// set-up's) cached that there was none
		commit(configuration);
	}

	private static DataGroup dataGroup(String name) {
		DataGroup result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
		result.setName(name);
		return CORE.getPersistence().save(result);
	}

	/** A tag, which only its owner reads (BasicUser has Tag in user scope). */
	private static Tag tag(User owner) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setName("Tag " + UUID.randomUUID());
		result.setBizUserId(owner.getId());
		return CORE.getPersistence().save(result);
	}

	private static <T extends org.skyve.domain.PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}
}
