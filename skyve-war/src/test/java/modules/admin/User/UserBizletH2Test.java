package modules.admin.User;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static util.RunAsTestData.job;
import static util.RunAsTestData.proxy;
import static util.RunAsTestData.report;
import static util.RunAsTestData.saveUser;
import static util.RunAsTestData.setColumn;

import java.util.List;
import java.util.Objects;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.mock.MockWebContext;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.springframework.mock.web.MockHttpSession;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Contact.ContactExtension;
import modules.admin.JobSchedule.JobScheduleExtension;
import modules.admin.ReportTemplate.ReportTemplateExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Group;
import modules.admin.domain.User;
import modules.admin.domain.User.GroupSelection;
import modules.admin.domain.UserProxy;
import util.AbstractH2Test;

/**
 * H2-backed tests for UserBizlet covering newInstance, preRerender,
 * preExecute, getVariantDomainValues, and refusing to make a user inactive while a schedule runs as them.
 */
@SuppressWarnings("static-method")
class UserBizletH2Test extends AbstractH2Test {

	private static final UserBizlet bizlet = new UserBizlet();

	private DataBuilder db;
	private UserExtension bean;
	private MockWebContext webContext;

	@BeforeEach
	void setup() {
		db = new DataBuilder().fixture(FixtureType.crud);
		bean = db.build(AdminDocument.USER);
		webContext = new MockWebContext();
	}

	// ---- newInstance ----

	@Test
	void newInstanceSetsCreatedDateTime() throws Exception {
		UserExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getCreatedDateTime());
	}

	@Test
	void newInstanceSetsWizardState() throws Exception {
		UserExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getWizardState());
	}

	@Test
	void newInstanceSetsGroupSelection() throws Exception {
		UserExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getGroupSelection());
	}

	// ---- preRerender: groupSelection ----

	@Test
	void preRerenderGroupSelectionNewGroupCreatesNewGroup() throws Exception {
		bean.setGroupSelection(GroupSelection.newGroup);

		bizlet.preRerender(User.groupSelectionPropertyName, bean, webContext);

		assertNotNull(bean.getNewGroup());
	}

	@Test
	void preRerenderGroupSelectionExistingGroupsClearsNewGroup() throws Exception {
		bean.setGroupSelection(GroupSelection.existingGroups);
		bean.setNewGroup(Group.newInstance());

		bizlet.preRerender(User.groupSelectionPropertyName, bean, webContext);

		assertThat(bean.getNewGroup(), is(nullValue()));
	}

	@Test
	void preRerenderNewPasswordWithNullPasswordDoesNotThrow() throws Exception {
		Assertions.assertDoesNotThrow(() -> bean.setNewPassword(null));
		bizlet.preRerender(User.newPasswordPropertyName, bean, webContext);
		// just should not throw
	}

	@Test
	void preRerenderNewPasswordWithValueDoesNotThrow() throws Exception {
		Assertions.assertDoesNotThrow(() -> bean.setNewPassword("testPassword123"));
		bizlet.preRerender(User.newPasswordPropertyName, bean, webContext);
		// just should not throw
	}

	@Test
	void preRerenderUnknownSourceDoesNotThrow() {
		Assertions.assertDoesNotThrow(() -> bizlet.preRerender("unknownSource", bean, webContext));
		// just should not throw
	}

	// ---- preExecute: Save ----

	@Test
	void preExecuteSaveWithNullNewGroupDoesNotAddGroup() throws Exception {
		bean.setNewGroup(null);
		int initialSize = bean.getGroups().size();

		UserExtension result = bizlet.preExecute(ImplicitActionName.Save, bean, null, webContext);
		assertNotNull(result);
		assertEquals(initialSize, result.getGroups().size());
	}

	@Test
	void preExecuteSaveWithNewGroupAddsGroupToList() throws Exception {
		modules.admin.Group.GroupExtension newGroup = Group.newInstance();
		newGroup.setName("TestGroup");
		bean.setNewGroup(newGroup);
		int initialSize = bean.getGroups().size();

		UserExtension result = bizlet.preExecute(ImplicitActionName.Save, bean, null, webContext);
		assertNotNull(result);
		assertEquals(initialSize + 1, result.getGroups().size());
	}

	// ---- preSave ----

	@Test
	void preSaveSetsUserAndContactBizUserIdToUserBizId() throws Exception {
		bean.setBizId("user-owned-id");
		ContactExtension contact = bean.getContact();
		assertNotNull(contact);
		bean.setBizUserId("previous-owner");
		contact.setBizUserId("previous-contact-owner");

		bizlet.preSave(bean);

		assertEquals("user-owned-id", bean.getBizUserId());
		assertEquals("user-owned-id", contact.getBizUserId());
	}

	/**
	 * A password change keeps removing every remember-me series of the user, on all devices, and no other user's.
	 * (Signing out removes only one series: see {@code SkyveRememberMeServicesTest}.)
	 */
	@Test
	void postSaveAfterAPasswordChangeRemovesAllTheUsersRememberMeTokens() throws Exception {
		Persistence p = CORE.getPersistence();
		String userName = bean.getBizCustomer() + '/' + bean.getUserName();
		String otherUserName = bean.getBizCustomer() + "/someoneElse";
		for (String[] row : new String[][] { { userName, "phone" }, { userName, "tablet" }, { userName, "pc" },
				{ otherUserName, "pc2" } }) {
			RememberMeTokens.add(p, bean.getBizCustomer(), row[0], row[1]);
		}
		CORE.getStash().put("passwordChanged", Boolean.TRUE);
		UserBizlet injected = new UserBizlet();
		java.lang.reflect.Field userService = UserBizlet.class.getDeclaredField("userService");
		userService.setAccessible(true);
		userService.set(injected, mock(UserService.class));

		injected.postSave(bean);

		assertEquals(0, tokenCount(p, userName));
		assertEquals(1, tokenCount(p, otherUserName));
	}

	/** Rows for the user on three devices and for another user on one, and a session for the user. */
	private String givenTokensAndASession(Persistence p) {
		String principal = bean.getBizCustomer() + '/' + bean.getUserName();
		for (String series : new String[] { "phone", "tablet", "pc" }) {
			RememberMeTokens.add(p, bean.getBizCustomer(), principal, series);
		}
		RememberMeTokens.add(p, bean.getBizCustomer(), bean.getBizCustomer() + "/someoneElse", "pc2");
		StateUtil.addSession(bean.getBizId(), new MockHttpSession(null, "phoneSession"));
		return principal;
	}

	private UserBizlet injectedBizlet() throws Exception {
		UserBizlet result = new UserBizlet();
		java.lang.reflect.Field userService = UserBizlet.class.getDeclaredField("userService");
		userService.setAccessible(true);
		userService.set(result, mock(UserService.class));
		return result;
	}

	@Test
	void postSaveOfADisabledUserRemovesAllTheirTokensAndSessions() throws Exception {
		Persistence p = CORE.getPersistence();
		String principal = givenTokensAndASession(p);
		bean.setInactive(Boolean.TRUE);

		injectedBizlet().postSave(bean);

		assertEquals(0, tokenCount(p, principal));
		assertEquals(1, tokenCount(p, bean.getBizCustomer() + "/someoneElse"));
		assertEquals(0, StateUtil.getSessionCount(bean.getBizId()));
	}

	@Test
	void postSaveOfAUserWhoIsNotActivatedRemovesAllTheirTokensAndSessions() throws Exception {
		Persistence p = CORE.getPersistence();
		String principal = givenTokensAndASession(p);
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.FALSE);

		injectedBizlet().postSave(bean);

		assertEquals(0, tokenCount(p, principal));
		assertEquals(0, StateUtil.getSessionCount(bean.getBizId()));
	}

	@Test
	void postSaveOfAnEnabledUserKeepsTheirTokensAndSessions() throws Exception {
		Persistence p = CORE.getPersistence();
		String principal = givenTokensAndASession(p);
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.TRUE);

		injectedBizlet().postSave(bean);

		assertEquals(3, tokenCount(p, principal));
		assertEquals(1, StateUtil.getSessionCount(bean.getBizId()));
		StateUtil.removeSessions(bean.getBizId());
	}

	/** Re-enabling a user must not bring back the cookies they had before they were disabled. */
	@Test
	void reEnablingADisabledUserDoesNotResurrectTheirOldTokens() throws Exception {
		Persistence p = CORE.getPersistence();
		String principal = givenTokensAndASession(p);
		UserBizlet injected = injectedBizlet();
		bean.setInactive(Boolean.TRUE);
		injected.postSave(bean);

		bean.setInactive(Boolean.FALSE);
		injected.postSave(bean);

		assertEquals(0, tokenCount(p, principal));
		assertEquals(0, StateUtil.getSessionCount(bean.getBizId()));
	}

	@Test
	void postDeleteRemovesAllTheUsersTokensAndSessionsButNoOneElses() throws Exception {
		Persistence p = CORE.getPersistence();
		String principal = givenTokensAndASession(p);

		injectedBizlet().postDelete(bean);

		assertEquals(0, tokenCount(p, principal));
		assertEquals(1, tokenCount(p, bean.getBizCustomer() + "/someoneElse"));
		assertEquals(0, StateUtil.getSessionCount(bean.getBizId()));
	}

	/** The old name's rows would sign in a later user created with that name. */
	@Test
	void renamingAUserRemovesTheOldNamesTokens() throws Exception {
		Persistence p = CORE.getPersistence();
		String oldPrincipal = givenTokensAndASession(p);
		String oldName = bean.getUserName();
		CORE.getStash().put("previousUserName", oldName);
		bean.setUserName("renamed" + oldName);
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.TRUE);
		RememberMeTokens.add(p, bean.getBizCustomer(), bean.getBizCustomer() + '/' + bean.getUserName(), "new");

		injectedBizlet().postSave(bean);

		assertEquals(0, tokenCount(p, oldPrincipal));
		assertEquals(1, tokenCount(p, bean.getBizCustomer() + '/' + bean.getUserName()));
	}

	/** The whole route: preSave notes the old name of a saved user, postSave removes its tokens. */
	@Test
	void renamingASavedUserThroughPreSaveAndPostSaveRemovesTheOldNamesTokens() throws Exception {
		Persistence p = CORE.getPersistence();
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.TRUE);
		UserExtension saved = p.save(bean);
		String oldPrincipal = saved.getBizCustomer() + '/' + saved.getUserName();
		RememberMeTokens.add(p, saved.getBizCustomer(), oldPrincipal, "oldPhone");
		saved.setUserName("renamed" + saved.getUserName());
		UserBizlet injected = injectedBizlet();

		injected.preSave(saved);
		injected.postSave(saved);

		assertEquals(0, tokenCount(p, oldPrincipal));
	}

	/**
	 * Renaming the public user's account makes the repository load the public user's name again (plan decision 65).
	 */
	@Test
	void renamingThePublicUserIsSeenByTheRepository() {
		Persistence p = CORE.getPersistence();
		// a bounded name: the fixture's random one with the "renamed" prefix could pass the 254 characters allowed
		bean.setUserName("public" + System.nanoTime());
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.TRUE);
		UserExtension saved = p.save(bean);
		ConfigurationExtension configuration = db.build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		// committed, so later tests in this JVM may read it: not DataBuilder's random password length
		configuration.setPasswordMinLength(Integer.valueOf(ConfigurationExtension.PASSWORD_DEFAULT_MIN_LENGTH));
		configuration.setPublicUser(saved);
		p.save(configuration);
		p.commit(false);
		p.begin();
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		assertEquals(saved.getUserName(), repository.retrievePublicUserName(CUSTOMER));

		String newName = "renamed" + saved.getUserName();
		saved.setUserName(newName);
		p.save(saved);
		p.commit(false);
		p.begin();

		assertEquals(newName, repository.retrievePublicUserName(CUSTOMER));
	}

	/**
	 * Saving a user without renaming them leaves the repository's public user name alone.
	 */
	@Test
	void savingAUserWithoutARenameLeavesThePublicUserNameAlone() throws Exception {
		Persistence p = CORE.getPersistence();
		bean.setInactive(Boolean.FALSE);
		bean.setActivated(Boolean.TRUE);
		UserExtension saved = p.save(bean);
		saved.setInactive(Boolean.TRUE);
		UserBizlet injected = injectedBizlet();
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository watched = spy(original);
		ProvidedRepositoryFactory.set(watched);
		try {
			injected.preSave(saved);
			injected.postSave(saved);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		verify(watched, never()).resetPublicUserName(anyString());
	}

	private static int tokenCount(Persistence p, String userName) {
		Number count = p.newSQL("select count(*) from ADM_UserToken where userName = :userName")
				.putParameter("userName", userName, false)
				.scalarResult(Number.class);
		return Objects.requireNonNull(count).intValue();
	}

	@Test
	void preSaveSetsContactBizDataGroupIdFromUsersDataGroup() throws Exception {
		ContactExtension contact = bean.getContact();
		assertNotNull(contact);
		DataGroup dataGroup = DataGroup.newInstance();
		dataGroup.setBizId("data-group-id");
		bean.setDataGroup(dataGroup);
		contact.setBizDataGroupId("previous-data-group");

		bizlet.preSave(bean);

		assertEquals("data-group-id", contact.getBizDataGroupId());
	}

	@Test
	void preSaveClearsContactBizDataGroupIdWhenUserHasNoDataGroup() throws Exception {
		ContactExtension contact = bean.getContact();
		assertNotNull(contact);
		bean.setDataGroup(null);
		contact.setBizDataGroupId("previous-data-group");

		bizlet.preSave(bean);

		assertThat(contact.getBizDataGroupId(), is(nullValue()));
	}

	// ---- getVariantDomainValues ----

	@Test
	void getVariantDomainValuesForGroupsReturnsList() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(User.groupsPropertyName);
		assertThat(result, is(notNullValue()));
		// May be empty in test DB but should not throw
	}

	@Test
	void getVariantDomainValuesForDataGroupReturnsList() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(User.dataGroupPropertyName);
		assertThat(result, is(notNullValue()));
	}

	@Test
	void getVariantDomainValuesForHomeModuleReturnsList() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(User.homeModulePropertyName);
		assertNotNull(result);
		assertFalse(result.isEmpty(), "Expected at least one accessible module");
	}

	@Test
	void getVariantDomainValuesForUnknownAttributeCallsSuper() {
		Assertions.assertDoesNotThrow(() -> bizlet.getVariantDomainValues("unknownAttribute"));
		// super returns null or empty - just should not throw
	}

	// ---- preSave: a user who runs schedules cannot be made inactive ----

	@Test
	void makingAUserInactiveIsRefusedWhileAnEnabledJobRunsAsThem() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		JobScheduleExtension job = p.save(job(proxy(user), Boolean.FALSE));

		user.setInactive(Boolean.TRUE);
		ValidationException e = assertThrows(ValidationException.class, () -> p.save(user));

		Message message = e.getMessages().get(0);
		assertIterableEquals(List.of(UserProxy.inactivePropertyName), message.getBindings());
		String text = message.getText();
		assertTrue(text.contains(job.getBizKey()), text);
	}

	@Test
	void makingAUserInactiveIsRefusedWhileAJobWithNoDisabledValueRunsAsThem() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		JobScheduleExtension job = p.save(job(proxy(user), null));

		user.setInactive(Boolean.TRUE);
		ValidationException e = assertThrows(ValidationException.class, () -> p.save(user));

		String text = e.getMessages().get(0).getText();
		assertTrue(text.contains(job.getBizKey()), text);
	}

	@Test
	void makingAUserInactiveNamesEveryScheduleThatRunsAsThem() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		UserProxyExtension runAs = proxy(user);
		JobScheduleExtension job = p.save(job(runAs, Boolean.FALSE));
		ReportTemplateExtension report = p.save(report(runAs, true));

		user.setInactive(Boolean.TRUE);
		ValidationException e = assertThrows(ValidationException.class, () -> p.save(user));

		String text = e.getMessages().get(0).getText();
		assertTrue(text.contains(job.getBizKey()), text);
		assertTrue(text.contains(report.getBizKey()), text);
	}

	@Test
	void aSecurityAdministratorWhoCannotSeeJobSchedulesIsStillRefused() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		JobScheduleExtension job = p.save(job(proxy(user), Boolean.FALSE));
		// SecurityAdministrator can save users but has no privileges on job schedules
		AbstractPersistence.get().setUser(saveUser("admin.SecurityAdministrator").toMetaDataUser());

		user.setInactive(Boolean.TRUE);
		ValidationException e = assertThrows(ValidationException.class, () -> p.save(user));

		String text = e.getMessages().get(0).getText();
		assertTrue(text.contains(job.getBizKey()), text);
	}

	@Test
	void anAlreadyInactiveUserCanBeSavedWhileAnEnabledJobRunsAsThem() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		p.save(job(proxy(user), Boolean.FALSE));
		String userId = user.getBizId();
		// Make the user inactive the way an import would, as the bizlet refuses it
		setColumn(AdminDocument.USER, UserProxy.inactivePropertyName, Boolean.TRUE, userId);
		p.evictCached(user);
		UserExtension inactive = Objects.requireNonNull(p.retrieve(AdminDocument.USER, userId));
		assertEquals(Boolean.TRUE, inactive.getInactive());

		// Switching inactive off and on again leaves originalValues holding the original TRUE
		inactive.setInactive(Boolean.FALSE);
		inactive.setInactive(Boolean.TRUE);
		UserExtension result = assertDoesNotThrow(() -> p.save(inactive));

		assertEquals(Boolean.TRUE, result.getInactive());
	}

	@Test
	void makingAUserInactiveIsAllowedWhenTheirOnlyJobIsDisabled() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		p.save(job(proxy(user), Boolean.TRUE));

		user.setInactive(Boolean.TRUE);
		UserExtension result = assertDoesNotThrow(() -> p.save(user));

		assertEquals(Boolean.TRUE, result.getInactive());
	}

	@Test
	void makingAUserInactiveIsAllowedWhenTheEnabledJobRunsAsAnotherUser() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		p.save(job(proxy(saveUser()), Boolean.FALSE));

		user.setInactive(Boolean.TRUE);
		UserExtension result = assertDoesNotThrow(() -> p.save(user));

		assertEquals(Boolean.TRUE, result.getInactive());
	}

	@Test
	void makingAUserInactiveIsAllowedWhenTheirEnabledJobBelongsToAnotherCustomer() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		JobScheduleExtension job = p.save(job(proxy(user), Boolean.FALSE));
		setColumn(AdminDocument.JOB_SCHEDULE, Bean.CUSTOMER_NAME, "anotherCustomer", job.getBizId());

		user.setInactive(Boolean.TRUE);
		UserExtension result = assertDoesNotThrow(() -> p.save(user));

		assertEquals(Boolean.TRUE, result.getInactive());
	}

	@Test
	void makingAUserInactiveIsRefusedWhileAScheduledReportRunsAsThem() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		ReportTemplateExtension report = p.save(report(proxy(user), true));

		user.setInactive(Boolean.TRUE);
		ValidationException e = assertThrows(ValidationException.class, () -> p.save(user));

		Message message = e.getMessages().get(0);
		assertIterableEquals(List.of(UserProxy.inactivePropertyName), message.getBindings());
		String text = message.getText();
		assertTrue(text.contains(report.getBizKey()), text);
	}

	@Test
	void makingAUserInactiveIsAllowedWhenTheirReportIsNotScheduled() {
		Persistence p = CORE.getPersistence();
		UserExtension user = saveUser();
		p.save(report(proxy(user), false));

		user.setInactive(Boolean.TRUE);
		UserExtension result = assertDoesNotThrow(() -> p.save(user));

		assertEquals(Boolean.TRUE, result.getInactive());
	}
}
