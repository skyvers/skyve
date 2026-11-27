package modules.admin.Configuration;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Assertions;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import util.AbstractH2Test;

import modules.admin.Group.GroupExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;

/**
 * H2-backed tests for {@link ConfigurationBizlet} covering preExecute and postSave branches.
 */
class ConfigurationBizletH2Test extends AbstractH2Test {

	private static final ConfigurationBizlet bizlet = new ConfigurationBizlet();
	private ConfigurationExtension bean;

	@BeforeEach
	void setUpBean() {
		bean = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
	}

	@Test
	void preExecuteNewInitializesStartup() throws Exception {
		@SuppressWarnings("null") // passes null on purpose
		ConfigurationExtension result = bizlet.preExecute(ImplicitActionName.New, bean, null, null);
		assertNotNull(result);
		assertNotNull(result.getStartup());
	}

	@Test
	void preExecuteEditDoesNotThrow() throws Exception {
		@SuppressWarnings("null") // passes null on purpose
		ConfigurationExtension result = bizlet.preExecute(ImplicitActionName.Edit, bean, null, null);
		assertNotNull(result);
	}

	@Test
	void postSaveWithNullTwoFactorFieldsDoesNotThrow() throws Exception {
		Assertions.assertDoesNotThrow(() -> bean.setTwoFactorType(null));
		bean.setTwofactorPushCodeTimeOutSeconds(null);
		bean.setTwoFactorEmailSubject(null);
		bean.setTwoFactorEmailBody(null);
		// Should complete without exception
		bizlet.postSave(bean);
	}

	/**
	 * Saving tells the repository the new public user's name, or none, only when the public user changed.
	 */
	@Test
	void postSavePrimesThePublicUserNameOnlyWhenThePublicUserChanged() throws Exception {
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository watched = spy(original);
		ProvidedRepositoryFactory.set(watched);
		try {
			bean.setBizVersion(Integer.valueOf(1));
			bean.originalValues().clear();
			bean.setTwoFactorEmailSubject("Another subject");
			bizlet.postSave(bean);
			verify(watched, never()).primePublicUserName(anyString(), any());

			UserExtension publicUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
			bean.setPublicUser(publicUser);
			bizlet.postSave(bean);
			verify(watched).primePublicUserName(CUSTOMER, publicUser.getUserName());

			bean.originalValues().clear();
			bean.setPublicUser(null);
			bizlet.postSave(bean);
			verify(watched).primePublicUserName(CUSTOMER, null);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Saving a new configuration tells the repository its first public user's name, though a new bean has no original
	 * values: it is new (its bizVersion is 0 when postSave runs). A repository that had kept "no public user" for the
	 * customer then sees the public user at once.
	 */
	@Test
	@SuppressWarnings({"static-method", "java:S1854"}) // save()'s result is always taken (learnings.md)
	void savingANewConfigurationPrimesItsFirstPublicUserName() {
		UserExtension publicUser = publicUser("public.first." + System.nanoTime());
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository watched = spy(original);
		ProvidedRepositoryFactory.set(watched);
		try {
			configuration = CORE.getPersistence().save(configuration);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		verify(watched).primePublicUserName(CUSTOMER, publicUser.getUserName());
	}

	/**
	 * Skyve's repository sees a saved change of public user at once, before the save commits, though it kept the name
	 * it loaded before.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSavedChangeOfPublicUserIsSeenBeforeItCommits() {
		UserExtension oldPublicUser = publicUser("public.old." + System.nanoTime());
		UserExtension newPublicUser = publicUser("public.new." + System.nanoTime());
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		// committed, so later tests in this JVM may read it: not DataBuilder's random password length
		configuration.setPasswordMinLength(Integer.valueOf(ConfigurationExtension.PASSWORD_DEFAULT_MIN_LENGTH));
		configuration.setPublicUser(oldPublicUser);
		configuration = saveAndCommit(configuration);
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		repository.resetPublicUserName(CUSTOMER);
		assertEquals(oldPublicUser.getUserName(), repository.retrievePublicUserName(CUSTOMER), "loaded");

		configuration.setPublicUser(newPublicUser);
		CORE.getPersistence().save(configuration);

		assertEquals(newPublicUser.getUserName(), repository.retrievePublicUserName(CUSTOMER), "before the commit");
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		assertEquals(newPublicUser.getUserName(), repository.retrievePublicUserName(CUSTOMER), "after the commit");
	}

	@Test
	void postSaveWithAllTwoFactorFieldsSetDoesNotThrow() throws Exception {
		Assertions.assertDoesNotThrow(() -> bean.setBizVersion(Integer.valueOf(0)));
		bean.setTwoFactorType(modules.admin.domain.Configuration.TwoFactorType.email);
		bean.setTwofactorPushCodeTimeOutSeconds(Integer.valueOf(300));
		bean.setTwoFactorEmailSubject("Verification Code");
		bean.setTwoFactorEmailBody("Your code is: {tfaCode}");
		// Should complete without exception (new bean with version 0)
		bizlet.postSave(bean);
	}

	/**
	 * Saves a user, not yet committed, to be the customer's public user.
	 */
	private static UserExtension publicUser(String userName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		// DataBuilder names groups with random lorem text, and group names are unique
		for (GroupExtension group : result.getGroups()) {
			group.setName("Group " + UUID.randomUUID().toString().substring(0, 20));
		}
		return CORE.getPersistence().save(result);
	}

	/**
	 * Saves and commits a configuration, so that the repository's own connection sees it, and begins again.
	 */
	private static ConfigurationExtension saveAndCommit(ConfigurationExtension configuration) {
		ConfigurationExtension result = CORE.getPersistence().save(configuration);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		return result;
	}
}
