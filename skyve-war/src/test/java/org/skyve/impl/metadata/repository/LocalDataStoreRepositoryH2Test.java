package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static util.RunAsTestData.job;
import static util.RunAsTestData.proxy;
import static util.RunAsTestData.report;
import static util.RunAsTestData.saveUser;
import static util.RunAsTestData.setColumn;

import java.util.Date;
import java.util.List;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.DateTime;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Startup.StartupBizlet;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.ReportTemplate.ReportTemplateExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminJob;
import modules.admin.domain.GroupRole;
import modules.admin.domain.JobSchedule;
import modules.admin.domain.ReportTemplate;
import modules.admin.domain.UserProxy;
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
	void loadingScheduledJobsFailsNamingTheJobWhoseRunAsUserIsInactive() {
		String jobName = AdminJob.J_BACKUP.scheduledJobName();
		UserExtension user = saveUser();
		String jobId = save(job(proxy(user), Boolean.FALSE)).getBizId();
		commit();
		try {
			setColumn(AdminDocument.USER, UserProxy.inactivePropertyName, Boolean.TRUE, user.getBizId());
			commit();
			LocalDataStoreRepository repository = new LocalDataStoreRepository();

			DomainException e = assertThrows(DomainException.class, repository::retrieveAllScheduledJobsForAllCustomers);

			String message = e.getMessage();
			assertTrue(message.contains(jobName), message);
			assertTrue(message.contains(jobId), message);
			assertTrue(message.contains(CUSTOMER + '/' + user.getUserName()), message);
			assertTrue(message.contains("inactive"), message);
			assertInstanceOf(SecurityException.class, e.getCause());
		}
		finally {
			setColumn(AdminDocument.JOB_SCHEDULE, JobSchedule.disabledPropertyName, Boolean.TRUE, jobId);
			commit();
		}
	}

	@Test
	void loadingScheduledReportsFailsNamingTheReportWhoseRunAsUserIsInactive() {
		UserExtension user = saveUser();
		ReportTemplateExtension report = save(report(proxy(user), true));
		String reportId = report.getBizId();
		commit();
		try {
			setColumn(AdminDocument.USER, UserProxy.inactivePropertyName, Boolean.TRUE, user.getBizId());
			commit();
			LocalDataStoreRepository repository = new LocalDataStoreRepository();

			DomainException e = assertThrows(DomainException.class, repository::retrieveAllScheduledReportsForAllCustomers);

			String message = e.getMessage();
			assertTrue(message.contains(Objects.requireNonNull(report.getName())), message);
			assertTrue(message.contains(reportId), message);
			assertTrue(message.contains(CUSTOMER + '/' + user.getUserName()), message);
			assertTrue(message.contains("inactive"), message);
			assertInstanceOf(SecurityException.class, e.getCause());
		}
		finally {
			unschedule(reportId);
		}
	}

	@Test
	void loadingScheduledReportsFailsNamingTheReportWithNoRunAsUser() {
		ReportTemplateExtension report = save(report(proxy(saveUser()), true));
		String reportId = report.getBizId();
		commit();
		try {
			setColumn(AdminDocument.REPORT_TEMPLATE, ReportTemplate.runAsPropertyName + "_id", (String) null, reportId);
			commit();
			LocalDataStoreRepository repository = new LocalDataStoreRepository();

			DomainException e = assertThrows(DomainException.class, repository::retrieveAllScheduledReportsForAllCustomers);

			String message = e.getMessage();
			assertTrue(message.contains(Objects.requireNonNull(report.getName())), message);
			assertTrue(message.contains(reportId), message);
			assertTrue(message.contains("no run as user"), message);
		}
		finally {
			unschedule(reportId);
		}
	}

	@Test
	void loadingScheduledReportsKeepsTheirStartAndEndTimes() {
		long now = (System.currentTimeMillis() / 1000L) * 1000L;
		DateTime startTime = new DateTime(now);
		DateTime endTime = new DateTime(now + 86_400_000L);
		ReportTemplateExtension report = report(proxy(saveUser()), true);
		report.setStartTime(startTime);
		report.setEndTime(endTime);
		String reportId = save(report).getBizId();
		commit();
		try {
			List<UserJobSchedule> schedules = new LocalDataStoreRepository().retrieveAllScheduledReportsForAllCustomers();

			org.skyve.job.JobSchedule schedule = schedules.stream()
															.map(UserJobSchedule::getJobSchedule)
															.filter(s -> reportId.equals(s.getUuid()))
															.findFirst()
															.orElseThrow();
			assertEquals(startTime.getTime(), time(schedule.getStartTime()));
			assertEquals(endTime.getTime(), time(schedule.getEndTime()));
		}
		finally {
			unschedule(reportId);
		}
	}

	private static long time(Date date) {
		return Objects.requireNonNull(date).getTime();
	}

	/**
	 * Unschedules a committed report so that it cannot break other tests that load every schedule.
	 */
	private static void unschedule(String reportId) {
		setColumn(AdminDocument.REPORT_TEMPLATE, ReportTemplate.scheduledPropertyName, Boolean.FALSE, reportId);
		commit();
	}

	private static <T extends PersistentBean> T save(T bean) {
		return CORE.getPersistence().save(bean);
	}

	/**
	 * Commits so that the repository, which reads with its own connection, sees the changes.
	 */
	private static void commit() {
		Persistence persistence = CORE.getPersistence();
		persistence.commit(false);
		persistence.begin();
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
		UserExtension result = save(user);
		commit();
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
