package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.repository.ProvidedRepository;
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
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests {@link CockpitEligibility}, the one check of who may be picked, notified or mailed (plan decision 65), against
 * security users committed to H2 and resolved by the real repository: a cockpit role of a user's own or through a
 * group, no roles, no cockpit role, an inactive user, a role of a module the customer lacks, the public user (with a
 * cockpit role), a failed public-user lookup, an unknown id, another customer's user, the resolution by permissions
 * alone with the customer's language, and the data group rule for a person chosen.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class CockpitEligibilityH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String OTHER_ROLE = "admin.ContactViewer";
	private static final String OTHER_CUSTOMER = "test";

	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private ProvidedRepository originalRepository;
	/** The ids of the security users this test moved to another customer. */
	private final List<String> movedUserIds = new ArrayList<>();

	@BeforeEach
	void switchTheCockpitOn() {
		cockpitRoles = ((CustomerImpl) CORE.getPersistence().getUser().getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		originalRepository = ProvidedRepositoryFactory.getNullSafe();
	}

	@AfterEach
	void switchTheCockpitOff() {
		ProvidedRepositoryFactory.set(originalRepository);
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		// back to the test's customer, so that the truncate deletes them with their contacts
		for (String userId : movedUserIds) {
			sql("update ADM_SecurityUser set bizCustomer = '" + CUSTOMER + "' where bizId = '" + userId + "'");
		}
	}

	@Test
	void aUserWithACockpitRoleOfTheirOwnIsEligible() {
		UserExtension alice = commit(user("alice", COCKPIT_ROLE));

		User result = new CockpitEligibility(CUSTOMER).recipient(alice.getBizId());

		assertNotNull(result);
		assertEquals(alice.getBizId(), result.getId());
		assertEquals("alice", result.getName());
		assertEquals(CUSTOMER, result.getCustomerName());
		assertTrue(result.canUseCockpit());
	}

	@Test
	void aCockpitRoleThatComesOnlyThroughAGroupCounts() {
		GroupExtension group = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.GROUP);
		group.setName("Cockpit " + UUID.randomUUID().toString().substring(0, 20));
		group.getRoles().clear();
		GroupRole role = GroupRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		group.addRolesElement(role);
		group = CORE.getPersistence().save(group);
		UserExtension bobby = user("bobby", null);
		bobby.addGroupsElement(group);
		bobby = commit(bobby);

		User result = new CockpitEligibility(CUSTOMER).recipient(bobby.getBizId());

		assertNotNull(result, "a role through a group is a cockpit role");
		assertTrue(result.canUseCockpit());
	}

	@Test
	void aUserWithNoRolesIsNotEligible() {
		// the repository finds no permissions for a user with no roles; saving one is refused, so its role is removed
		// afterwards, as an edit of the data store would
		UserExtension carol = commit(user("carol", COCKPIT_ROLE));
		sql("delete from ADM_SecurityUserRole where parent_id = '" + carol.getBizId() + "'");

		assertNull(new CockpitEligibility(CUSTOMER).recipient(carol.getBizId()));
	}

	@Test
	void aUserWithRolesButNoCockpitRoleIsNotEligible() {
		UserExtension danny = commit(user("danny", OTHER_ROLE));

		assertNull(new CockpitEligibility(CUSTOMER).recipient(danny.getBizId()));
	}

	@Test
	void anInactiveUserIsNotEligibleThoughTheyHaveACockpitRole() {
		// the repository finds no permissions for an inactive user
		UserExtension erica = user("erica", COCKPIT_ROLE);
		erica.setInactive(Boolean.TRUE);
		erica = commit(erica);

		assertNull(new CockpitEligibility(CUSTOMER).recipient(erica.getBizId()));
	}

	@Test
	void thePublicUserIsNotEligibleThoughTheyHaveACockpitRoleAndCostNoRoleLookup() {
		UserExtension publicUser = makePublicUser(user("public" + System.nanoTime(), COCKPIT_ROLE));
		ProvidedRepository watched = watch();

		CockpitEligibility eligibility = new CockpitEligibility(CUSTOMER);

		assertEquals(publicUser.getUserName(), eligibility.getPublicUserName());
		assertNull(eligibility.recipient(publicUser.getBizId()));
		verify(watched, never()).retrieveUser(anyString());
	}

	@Test
	void aPublicUserLookupThatFailsFailsClosed() {
		ProvidedRepository failing = watch();
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);

		assertThrows(DomainException.class, () -> new CockpitEligibility(CUSTOMER),
						"no check can be made, so nobody is taken for an ordinary user");
	}

	@Test
	void thePublicUserNameIsLookedUpOnceAndEachUserResolvedOnce() {
		UserExtension alice = commit(user("alice", COCKPIT_ROLE));
		UserExtension danny = commit(user("danny", OTHER_ROLE));
		ProvidedRepository watched = watch();

		CockpitEligibility eligibility = new CockpitEligibility(CUSTOMER);
		User first = Objects.requireNonNull(eligibility.recipient(alice.getBizId()), "alice is eligible");
		User again = eligibility.recipient(alice.getBizId());
		User chosen = eligibility.recipientChosenBy(first, alice.getBizId());
		eligibility.recipient(danny.getBizId());
		eligibility.recipient(danny.getBizId());

		assertSame(first, again, "the same answer, kept");
		assertSame(first, chosen, "the same answer, kept");
		verify(watched, times(1)).retrievePublicUserName(CUSTOMER);
		verify(watched, times(1)).populatePermissions(argThat(user -> "alice".equals(user.getName())));
		verify(watched, times(1)).populatePermissions(argThat(user -> "danny".equals(user.getName())));
	}

	/**
	 * A person is resolved as the cockpit job resolves a reminder's owner, by their roles and permissions alone, not by
	 * {@code retrieveUser}, which also builds every module's menu for them; they take the customer's language.
	 */
	@Test
	void aPersonIsResolvedByTheirPermissionsAloneAndTakesTheCustomersLanguage() {
		UserExtension alice = commit(user("alice", COCKPIT_ROLE));
		CustomerImpl customer = (CustomerImpl) CORE.getPersistence().getUser().getCustomer();
		String originalLanguageTag = customer.getLanguageTag();
		ProvidedRepository watched = watch();
		User result;
		customer.setLanguageTag("de");
		try {
			result = new CockpitEligibility(CUSTOMER).recipient(alice.getBizId());
		}
		finally {
			customer.setLanguageTag(originalLanguageTag);
		}

		assertNotNull(result);
		assertEquals("de", result.getLanguageTag(), "the customer's language, for the digest");
		verify(watched, never()).retrieveUser(anyString());
		verify(watched, never()).resetMenus(any(User.class));
	}

	/**
	 * A role naming a module the customer lacks makes the repository throw a {@code MetaDataException}; that person is
	 * not eligible, and the call that asked about them carries on.
	 */
	@Test
	void aUserWithARoleOfAModuleTheCustomerLacksIsNotEligible() {
		UserExtension gemma = commit(user("gemma", COCKPIT_ROLE));
		sql("update ADM_SecurityUserRole set roleName = 'noSuchModule.Role' where parent_id = '" + gemma.getBizId() + "'");
		UserExtension alice = commit(user("alice", COCKPIT_ROLE));
		CockpitEligibility eligibility = new CockpitEligibility(CUSTOMER);

		assertNull(eligibility.recipient(gemma.getBizId()));
		assertNotNull(eligibility.recipient(alice.getBizId()), "the next person is judged as usual");
	}

	@Test
	void anUnknownIdIsNotEligible() {
		assertNull(new CockpitEligibility(CUSTOMER).recipient(UUID.randomUUID().toString()));
	}

	@Test
	void aUserOfAnotherCustomerIsNotEligible() {
		UserExtension frank = commit(user("frank", COCKPIT_ROLE));
		assertNotNull(new CockpitEligibility(CUSTOMER).recipient(frank.getBizId()), "eligible in their own customer");

		moveToCustomer(frank, OTHER_CUSTOMER);

		assertNull(new CockpitEligibility(CUSTOMER).recipient(frank.getBizId()));
	}

	@Test
	void aPersonChosenMustBeInTheChoosersDataGroupWhenTheChooserHasOne() {
		DataGroup groupA = dataGroup("Group A");
		DataGroup groupB = dataGroup("Group B");
		UserExtension inA = user("alice", COCKPIT_ROLE);
		inA.setDataGroup(groupA);
		inA = commit(inA);
		UserExtension otherInA = user("bobby", COCKPIT_ROLE);
		otherInA.setDataGroup(groupA);
		otherInA = commit(otherInA);
		UserExtension inB = user("carol", COCKPIT_ROLE);
		inB.setDataGroup(groupB);
		inB = commit(inB);
		UserExtension inNone = commit(user("danny", COCKPIT_ROLE));
		CockpitEligibility eligibility = new CockpitEligibility(CUSTOMER);
		User chooserInA = eligibility.recipient(inA.getBizId());
		User chooserInNone = eligibility.recipient(inNone.getBizId());
		assertNotNull(chooserInA);
		assertNotNull(chooserInNone);

		assertNotNull(eligibility.recipientChosenBy(chooserInA, otherInA.getBizId()), "the same data group");
		assertNull(eligibility.recipientChosenBy(chooserInA, inB.getBizId()), "another data group");
		assertNull(eligibility.recipientChosenBy(chooserInA, inNone.getBizId()), "no data group");
		assertNotNull(eligibility.recipientChosenBy(chooserInNone, inB.getBizId()), "a chooser with no data group chooses from any");
		assertNotNull(eligibility.recipient(inB.getBizId()), "a recipient who is not chosen has no data group rule");
	}

	@Test
	void aPersonChosenMustStillBeEligible() {
		UserExtension alice = commit(user("alice", COCKPIT_ROLE));
		UserExtension danny = commit(user("danny", OTHER_ROLE));
		CockpitEligibility eligibility = new CockpitEligibility(CUSTOMER);
		User chooser = eligibility.recipient(alice.getBizId());
		assertNotNull(chooser);

		assertNull(eligibility.recipientChosenBy(chooser, danny.getBizId()));
	}

	/**
	 * A security user, not yet saved, with no groups or data group, and the one role given, or none.
	 */
	private static UserExtension user(String userName, String roleName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		if (roleName != null) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			result.addRolesElement(role);
		}
		return result;
	}

	private static DataGroup dataGroup(String name) {
		DataGroup result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
		result.setName(name);
		return CORE.getPersistence().save(result);
	}

	/**
	 * Saves a user and makes them the customer's public user, committed so that the repository's own connection sees
	 * it.
	 */
	private static UserExtension makePublicUser(UserExtension user) {
		UserExtension publicUser = CORE.getPersistence().save(user);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		commit(configuration);
		return publicUser;
	}

	/**
	 * Installs a spy of the repository, so that its calls can be counted or made to fail; the original is restored
	 * after each test.
	 */
	private ProvidedRepository watch() {
		ProvidedRepository result = spy(originalRepository);
		ProvidedRepositoryFactory.set(result);
		return result;
	}

	/**
	 * Moves a security user to another customer.
	 */
	private void moveToCustomer(UserExtension user, String customerName) {
		movedUserIds.add(user.getBizId());
		sql("update ADM_SecurityUser set bizCustomer = '" + customerName + "' where bizId = '" + user.getBizId() + "'");
	}

	/**
	 * Saves and commits a bean, so that the repository's own connection sees it.
	 */
	private static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	private static void sql(String statement) {
		Persistence p = CORE.getPersistence();
		p.newSQL(statement).execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}
}
