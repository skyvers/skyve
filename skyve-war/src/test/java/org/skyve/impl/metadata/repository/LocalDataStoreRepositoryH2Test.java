package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository.PublicUserName;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.persistence.DataStore;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Startup.StartupBizlet;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.GroupRole;
import modules.admin.domain.UserRole;
import util.AbstractH2Test;

@SuppressWarnings("static-method")
class LocalDataStoreRepositoryH2Test extends AbstractH2Test {
	@Test
	void retrievePublicUserNameReturnsNullWhenNoPublicUserConfigured() {
		ConfigurationExtension configuration = saveConfiguration(null);

		LocalDataStoreRepository repository = new LocalDataStoreRepository();

		assertNull(repository.retrievePublicUserName(CUSTOMER));
		assertNotNull(configuration.getBizId());
	}

	@Test
	void retrievePublicUserNameReturnsConfiguredPublicUserName() {
		String expectedUserName = "public." + System.nanoTime();
		UserExtension publicUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		publicUser.setUserName(expectedUserName);
		publicUser = CORE.getPersistence().save(publicUser);
		saveConfiguration(publicUser);

		LocalDataStoreRepository repository = new LocalDataStoreRepository();

		assertEquals(expectedUserName, repository.retrievePublicUserName(CUSTOMER));
	}

	/**
	 * A kept name takes no connection: with the data store unreachable, the second lookup still answers.
	 */
	@Test
	void aKeptNameTakesNoConnection() {
		String expectedUserName = "public." + System.nanoTime();
		saveConfiguration(publicUser(expectedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		assertEquals(expectedUserName, repository.retrievePublicUserName(CUSTOMER));

		assertEquals(expectedUserName, withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)));
	}

	/**
	 * A customer without a public user is kept too, so asking again takes no connection either.
	 */
	@Test
	void noPublicUserIsKeptToo() {
		saveConfiguration(null);
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		assertNull(repository.retrievePublicUserName(CUSTOMER));

		assertNull(withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)));
	}

	/**
	 * A failed lookup throws, with the failure as its cause, and keeps nothing: the next lookup asks again and gets
	 * the name, not "none".
	 */
	@Test
	void aFailedLookupThrowsAndKeepsNothing() {
		String expectedUserName = "public." + System.nanoTime();
		saveConfiguration(publicUser(expectedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();

		DomainException failure = withUnreachableDataStore(() -> assertThrows(DomainException.class,
																				() -> repository.retrievePublicUserName(CUSTOMER)));

		assertNotNull(failure.getCause());
		assertEquals(expectedUserName, repository.retrievePublicUserName(CUSTOMER));
	}

	/**
	 * A change made directly in the database is not seen while the old name is kept; a reset loads the new one.
	 */
	@Test
	void aResetLoadsTheNameAgain() {
		String oldUserName = "public.old." + System.nanoTime();
		String newUserName = "public.new." + System.nanoTime();
		ConfigurationExtension configuration = saveConfiguration(publicUser(oldUserName));
		UserExtension newPublicUser = publicUser(newUserName);
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		assertEquals(oldUserName, repository.retrievePublicUserName(CUSTOMER));

		CORE.getPersistence().newSQL("update ADM_Configuration set publicUser_id = :publicUserId where bizId = :bizId")
								.putParameter("publicUserId", newPublicUser.getBizId(), false)
								.putParameter(Bean.DOCUMENT_ID, configuration.getBizId(), false)
								.execute();
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		assertEquals(oldUserName, repository.retrievePublicUserName(CUSTOMER), "kept");

		repository.resetPublicUserName(CUSTOMER);

		assertEquals(newUserName, repository.retrievePublicUserName(CUSTOMER));
	}

	/**
	 * A kept name expires 30 minutes after it was loaded.
	 */
	@Test
	void aKeptNameExpiresAfter30Minutes() {
		long loaded = -5L; // System.nanoTime() can be negative
		PublicUserName kept = new PublicUserName("public", loaded);

		assertEquals(30L, TimeUnit.NANOSECONDS.toMinutes(LocalDataStoreRepository.PUBLIC_USER_NAME_LIFETIME_NANOS));
		assertTrue(kept.isFresh(loaded));
		assertTrue(kept.isFresh(loaded + LocalDataStoreRepository.PUBLIC_USER_NAME_LIFETIME_NANOS - 1L));
		assertFalse(kept.isFresh(loaded + LocalDataStoreRepository.PUBLIC_USER_NAME_LIFETIME_NANOS));
	}

	@Test
	void retrieveUserLoadsLegacyIdForUserWithDirectRole() {
		String userName = "legacy.role." + System.nanoTime();
		UserExtension user = user(userName, "BHM-42");
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		user.addRolesElement(role);
		saveAndCommit(user);

		UserImpl result = new LocalDataStoreRepository().retrieveUser(CUSTOMER + '/' + userName);

		assertNotNull(result);
		assertEquals("BHM-42", result.getLegacyId());
	}

	@Test
	void retrieveUserLoadsLegacyIdForUserWithGroupRoleOnly() {
		long suffix = System.nanoTime();
		String userName = "legacy.group." + suffix;
		GroupExtension group = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.GROUP);
		group.setName("legacy-group-" + suffix);
		group.getRoles().clear();
		GroupRole role = GroupRole.newInstance();
		role.setRoleName("admin.BasicUser");
		group.addRolesElement(role);
		group = CORE.getPersistence().save(group);
		UserExtension user = user(userName, "BHM-43");
		user.addGroupsElement(group);
		saveAndCommit(user);

		UserImpl result = new LocalDataStoreRepository().retrieveUser(CUSTOMER + '/' + userName);

		assertNotNull(result);
		assertEquals("BHM-43", result.getLegacyId());
	}

	@Test
	void retrieveUserLoadsNullLegacyIdWhenUserHasNone() {
		String userName = "legacy.none." + System.nanoTime();
		UserExtension user = user(userName, null);
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		user.addRolesElement(role);
		saveAndCommit(user);

		UserImpl result = new LocalDataStoreRepository().retrieveUser(CUSTOMER + '/' + userName);

		assertNotNull(result);
		assertNull(result.getLegacyId());
	}

	/**
	 * Calls with {@link UtilImpl#DATA_STORE} naming a JDBC driver that does not exist, so that any connection the call
	 * asks for fails, then puts the data store back.
	 */
	private static <T> T withUnreachableDataStore(Supplier<T> call) {
		DataStore reachable = UtilImpl.DATA_STORE;
		UtilImpl.DATA_STORE = new DataStore("org.skyve.NoSuchDriver", "jdbc:nosuchdriver:", reachable.getDialectClassName());
		try {
			return call.get();
		}
		finally {
			UtilImpl.DATA_STORE = reachable;
		}
	}

	/**
	 * Saves a user, not yet committed, to be a customer's public user.
	 */
	private static UserExtension publicUser(String userName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		return CORE.getPersistence().save(result);
	}

	private static UserExtension user(String userName, String legacyId) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setLegacyId(legacyId);
		result.getGroups().clear();
		result.getRoles().clear();
		return result;
	}

	private static UserExtension saveAndCommit(UserExtension user) {
		UserExtension result = CORE.getPersistence().save(user);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		return result;
	}

	private static ConfigurationExtension saveConfiguration(UserExtension publicUser) {
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		configuration = CORE.getPersistence().save(configuration);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		return configuration;
	}
}
