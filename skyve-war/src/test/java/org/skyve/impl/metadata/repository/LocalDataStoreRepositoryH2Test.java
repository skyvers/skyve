package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.DateTime;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Startup.StartupBizlet;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.JobSchedule.JobScheduleExtension;
import modules.admin.ReportTemplate.ReportTemplateExtension;
import modules.admin.User.UserExtension;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.GroupRole;
import modules.admin.domain.JobSchedule;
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

	@Test
	void retrieveAllScheduledJobsLoadsStartAndEndTimes() {
		DateTime startTime = new DateTime(1_900_000_000_000L);
		DateTime endTime = new DateTime(1_900_086_400_000L);
		JobScheduleExtension schedule = JobSchedule.newInstance();
		schedule.setJobName("admin.TestJob");
		schedule.setDisabled(Boolean.FALSE);
		schedule.setStartTime(startTime);
		schedule.setEndTime(endTime);
		schedule.setRunAs(runAs().toUserProxy());
		schedule = CORE.getPersistence().save(schedule);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();

		org.skyve.job.JobSchedule result = find(new LocalDataStoreRepository().retrieveAllScheduledJobsForAllCustomers(), schedule.getBizId());

		assertEquals(startTime, result.getStartTime());
		assertEquals(endTime, result.getEndTime());
	}

	@Test
	void retrieveAllScheduledReportsLoadsStartAndEndTimes() {
		DateTime startTime = new DateTime(1_900_000_000_000L);
		DateTime endTime = new DateTime(1_900_086_400_000L);
		ReportTemplateExtension report = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.REPORT_TEMPLATE);
		report.setAllHours("*");
		report.setAllDays("*");
		report.setAllMonths("*");
		report.setAllWeekdays("*");
		report.setScheduled(Boolean.TRUE);
		report.setStartTime(startTime);
		report.setEndTime(endTime);
		UserProxyExtension runAs = runAs().toUserProxy();
		report.setRunAs(runAs);
		report.addUsersToEmailElement(runAs);
		report = CORE.getPersistence().save(report);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();

		org.skyve.job.JobSchedule result = find(new LocalDataStoreRepository().retrieveAllScheduledReportsForAllCustomers(), report.getBizId());

		assertEquals(startTime, result.getStartTime());
		assertEquals(endTime, result.getEndTime());
	}

	private static UserExtension runAs() {
		UserExtension result = user("schedule.runas." + System.nanoTime(), null);
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		result.addRolesElement(role);
		return saveAndCommit(result);
	}

	private static org.skyve.job.JobSchedule find(List<UserJobSchedule> schedules, String bizId) {
		for (UserJobSchedule schedule : schedules) {
			org.skyve.job.JobSchedule result = schedule.getJobSchedule();
			if (bizId.equals(result.getUuid())) {
				return result;
			}
		}
		throw new AssertionError("No schedule found for " + bizId);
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
