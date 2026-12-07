package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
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

import java.sql.Connection;
import java.sql.Driver;
import java.sql.DriverManager;
import java.sql.DriverPropertyInfo;
import java.sql.SQLException;
import java.sql.SQLFeatureNotSupportedException;
import java.util.Date;
import java.util.List;
import java.util.Objects;
import java.util.Properties;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;
import java.util.logging.Logger;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.DateTime;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository.PublicUserName;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.persistence.DataStore;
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
	/** A customer with no configuration. */
	private static final String OTHER_CUSTOMER = "other";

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
	 * Resetting one customer leaves another customer's kept answer alone.
	 */
	@Test
	void aResetForgetsOnlyItsCustomer() {
		String expectedUserName = "public." + System.nanoTime();
		saveConfiguration(publicUser(expectedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		assertEquals(expectedUserName, repository.retrievePublicUserName(CUSTOMER));
		assertNull(repository.retrievePublicUserName(OTHER_CUSTOMER));

		repository.resetPublicUserName(OTHER_CUSTOMER);

		assertEquals(expectedUserName, withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)), "still kept");
		assertThrows(DomainException.class,
						() -> withUnreachableDataStore(() -> repository.retrievePublicUserName(OTHER_CUSTOMER)),
						"forgotten, so loaded again");
	}

	/**
	 * A name the repository is told replaces what it kept, and is answered without a connection.
	 */
	@Test
	void aToldNameIsAnsweredWithoutAConnection() {
		String loadedUserName = "public.loaded." + System.nanoTime();
		String toldUserName = "public.told." + System.nanoTime();
		saveConfiguration(publicUser(loadedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		assertEquals(loadedUserName, repository.retrievePublicUserName(CUSTOMER));

		repository.primePublicUserName(CUSTOMER, toldUserName);
		assertEquals(toldUserName, withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)));

		repository.primePublicUserName(CUSTOMER, null);
		assertNull(withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)), "none, told");
	}

	/**
	 * A load that a prime overtook answers what it read but keeps what the repository was told.
	 */
	@Test
	void aLoadThatAPrimeOvertookKeepsTheToldName() {
		String loadedUserName = "public.loaded." + System.nanoTime();
		String toldUserName = "public.told." + System.nanoTime();
		saveConfiguration(publicUser(loadedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();

		String answer = withHookedDataStore(() -> repository.primePublicUserName(CUSTOMER, toldUserName),
											() -> repository.retrievePublicUserName(CUSTOMER));

		assertEquals(loadedUserName, answer, "what the load read");
		assertEquals(toldUserName, withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)), "what is kept");
	}

	/**
	 * A load that a reset overtook keeps nothing, so the next lookup loads again.
	 */
	@Test
	void aLoadThatAResetOvertookKeepsNothing() {
		String loadedUserName = "public." + System.nanoTime();
		saveConfiguration(publicUser(loadedUserName));
		LocalDataStoreRepository repository = new LocalDataStoreRepository();

		String answer = withHookedDataStore(() -> repository.resetPublicUserName(CUSTOMER),
											() -> repository.retrievePublicUserName(CUSTOMER));

		assertEquals(loadedUserName, answer);
		assertThrows(DomainException.class,
						() -> withUnreachableDataStore(() -> repository.retrievePublicUserName(CUSTOMER)),
						"nothing kept, so loaded again");
	}

	/**
	 * A scheduled report's schedule carries its start and end times.
	 */
	@Test
	void scheduledReportsCarryTheirStartAndEndTimes() {
		UserExtension runAs = user("report.runner." + System.nanoTime(), null);
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		runAs.addRolesElement(role);
		runAs = saveAndCommit(runAs);
		ReportTemplateExtension report = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.REPORT_TEMPLATE);
		DateTime start = new DateTime(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(1));
		DateTime end = new DateTime(System.currentTimeMillis() + TimeUnit.DAYS.toMillis(1));
		report.setScheduled(Boolean.FALSE);
		report.setCronExpression("0 0 12 * * ?");
		report.setStartTime(start);
		report.setEndTime(end);
		report = CORE.getPersistence().save(report);
		String reportId = report.getBizId();
		// scheduled directly, past the schedule's validation (recipients, hours), which this test is not about
		CORE.getPersistence().newSQL("update ADM_ReportTemplate set scheduled = true, runAs_id = :runAs where bizId = :bizId")
								.putParameter("runAs", runAs.getBizId(), false)
								.putParameter(Bean.DOCUMENT_ID, reportId, false)
								.execute();
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();

		org.skyve.job.JobSchedule schedule = new LocalDataStoreRepository().retrieveAllScheduledReportsForAllCustomers().stream()
								.map(UserJobSchedule::getJobSchedule)
								.filter(s -> reportId.equals(s.getUuid()))
								.findFirst()
								.orElseThrow();

		assertEquals(start.getTime(), Objects.requireNonNull(schedule.getStartTime()).getTime());
		assertEquals(end.getTime(), Objects.requireNonNull(schedule.getEndTime()).getTime());
	}

	/**
	 * A kept name expires 30 minutes after it was loaded. Expiry is checked here on the entry: driving it through
	 * {@link LocalDataStoreRepository#retrievePublicUserName(String)} would need a clock the repository does not have.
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
	 * Calls with {@link UtilImpl#DATA_STORE} opening its connections through {@link HookedDriver}, which runs the hook
	 * as the call's connection is opened, then puts the data store back.
	 */
	private static <T> T withHookedDataStore(Runnable hook, Supplier<T> call) {
		DataStore reachable = UtilImpl.DATA_STORE;
		HookedDriver.realUrl = reachable.getJdbcUrl();
		HookedDriver.hook = hook;
		UtilImpl.DATA_STORE = new DataStore(HookedDriver.class.getName(),
												HookedDriver.URL,
												reachable.getUserName(),
												reachable.getPassword(),
												reachable.getDialectClassName());
		try {
			return call.get();
		}
		finally {
			UtilImpl.DATA_STORE = reachable;
			HookedDriver.hook = null;
		}
	}

	/**
	 * A JDBC driver that runs a hook as it opens a connection, then opens it with the data store it stands in for, so
	 * that a test can act while a load is under way.
	 */
	static final class HookedDriver implements Driver {
		static final String URL = "jdbc:skyvehook:";
		static volatile String realUrl;
		static volatile Runnable hook;

		static {
			try {
				DriverManager.registerDriver(new HookedDriver());
			}
			catch (SQLException e) {
				throw new ExceptionInInitializerError(e);
			}
		}

		@Override
		@SuppressWarnings("resource") // the caller owns the connection, as Driver.connect's contract says
		public Connection connect(String url, Properties info) throws SQLException {
			if (! acceptsURL(url)) {
				return null;
			}
			Runnable run = hook;
			if (run != null) {
				run.run();
			}
			return DriverManager.getConnection(realUrl, info);
		}

		@Override
		public boolean acceptsURL(String url) {
			return (url != null) && url.startsWith(URL);
		}

		@Override
		public DriverPropertyInfo[] getPropertyInfo(String url, Properties info) {
			return new DriverPropertyInfo[0];
		}

		@Override
		public int getMajorVersion() {
			return 1;
		}

		@Override
		public int getMinorVersion() {
			return 0;
		}

		@Override
		public boolean jdbcCompliant() {
			return false;
		}

		@Override
		public Logger getParentLogger() throws SQLFeatureNotSupportedException {
			throw new SQLFeatureNotSupportedException();
		}
	}

	/**
	 * Saves a user, not yet committed, to be a customer's public user.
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
		// committed, so later tests in this JVM may read it: not DataBuilder's random password length
		configuration.setPasswordMinLength(Integer.valueOf(ConfigurationExtension.PASSWORD_DEFAULT_MIN_LENGTH));
		configuration.setPublicUser(publicUser);
		configuration = CORE.getPersistence().save(configuration);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		return configuration;
	}
}
