package org.skyve.impl.job;

import static org.hamcrest.CoreMatchers.instanceOf;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.not;
import static org.hamcrest.CoreMatchers.sameInstance;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.ArgumentMatcher;
import org.quartz.CronScheduleBuilder;
import org.quartz.CronTrigger;
import org.quartz.JobBuilder;
import org.quartz.JobDataMap;
import org.quartz.JobDetail;
import org.quartz.JobExecutionContext;
import org.quartz.JobKey;
import org.quartz.ObjectAlreadyExistsException;
import org.quartz.Scheduler;
import org.quartz.SchedulerException;
import org.quartz.SimpleTrigger;
import org.quartz.Trigger;
import org.quartz.TriggerBuilder;
import org.quartz.TriggerKey;
import org.quartz.UnableToInterruptJobException;
import org.quartz.impl.matchers.GroupMatcher;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.backup.RestoreJob;
import org.skyve.impl.agent.StoredDefinitionCheckJob;
import org.skyve.impl.cockpit.CockpitJob;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.job.JobDescription;
import org.skyve.job.JobSchedule;
import org.skyve.job.ViewBackgroundTask;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

/**
 * Verifies Quartz job construction, validation and scheduling through Skyve's scheduler facade.
 *
 * <p>Content garbage-collection coverage confirms both an immediate manual trigger and registration
 * of the internal cron job with its stable job identity and configured cron expression.
 */
@SuppressWarnings({"static-method", "boxing"})
class QuartzJobSchedulerTest {
	private Scheduler originalScheduler;
	private Scheduler scheduler;

	@BeforeEach
	void setUp() throws Exception {
		originalScheduler = getScheduler();
		scheduler = mock(Scheduler.class);
		setScheduler(scheduler);
	}

	@AfterEach
	void tearDown() throws Exception {
		setScheduler(originalScheduler);
		unbindPersistenceFromThread();
	}

	@Test
	void runOneShotJobSchedulesTriggerWithJobData() throws Exception {
		JobMetaData job = job("mod", "job", "Display");
		Bean bean = mock(Bean.class);
		User user = user("customer");

		new QuartzJobScheduler().runOneShotJob(job, bean, user, 7);

		Trigger trigger = scheduledTrigger();
		assertThat(trigger.getJobKey().getGroup(), is("mod"));
		assertThat(trigger.getJobKey().getName(), is("job"));
		assertThat(trigger.getKey().getGroup(), is("customer"));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.DISPLAY_NAME_JOB_PARAMETER_KEY), is("Display"));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.BEAN_JOB_PARAMETER_KEY), is(sameInstance(bean)));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.SLEEP_JOB_PARAMETER_KEY), is(Integer.valueOf(7)));
	}

	@Test
	void runOneShotJobWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();
		JobMetaData metaData = job("mod", "job", "Display");
		User currentUser = user("customer");

		DomainException thrown = assertThrows(DomainException.class,
				() -> quartzJobScheduler.runOneShotJob(metaData, null, currentUser));

		assertThat(thrown.getMessage(), is("Cannot schedule job Display"));
	}

	@Test
	void runOneShotJobConvertsDuplicateTriggerToValidationException() throws Exception {
		doThrow(new ObjectAlreadyExistsException("duplicate")).when(scheduler).scheduleJob(any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();
		JobMetaData metaData = job("mod", "job", "Display");
		User currentUser = user("customer");

		assertThrows(ValidationException.class,
				() -> quartzJobScheduler.runOneShotJob(metaData, null, currentUser));
	}

	@Test
	void scheduleOneShotJobUsesRequestedStartTime() throws Exception {
		Date start = new Date(System.currentTimeMillis() + 60_000L);
		JobMetaData job = job("mod", "job", "Display");

		new QuartzJobScheduler().scheduleOneShotJob(job, null, user("customer"), start);

		Trigger trigger = scheduledTrigger();
		assertThat(trigger.getStartTime(), is(start));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.DISPLAY_NAME_JOB_PARAMETER_KEY), is("Display"));
	}

	@Test
	void scheduleJobParsesModuleJobNameAndBuildsCronTrigger() throws Exception {
		JobSchedule schedule = new JobSchedule();
		schedule.setUuid("schedule-id");
		schedule.setJobName("mod.job");
		schedule.setCronExpression("0 0 12 * * ?");
		schedule.setStartTime(new Date(System.currentTimeMillis() + 60_000L));
		schedule.setEndTime(new Date(System.currentTimeMillis() + 120_000L));
		JobMetaData job = job("mod", "job", "Display");
		Module module = mock(Module.class);
		when(module.getJob("job")).thenReturn(job);
		User user = user("customer");
		when(user.getCustomer().getModule("mod")).thenReturn(module);

		new QuartzJobScheduler().scheduleJob(schedule, user);

		Trigger trigger = scheduledTrigger();
		assertThat(trigger.getKey(), is(new TriggerKey("schedule-id", "customer")));
		assertThat(trigger.getJobKey().getGroup(), is("mod"));
		assertThat(trigger.getJobKey().getName(), is("job"));
		assertThat(trigger.getJobDataMap().get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
	}

	@Test
	void runBackgroundTaskSchedulesQuartzJobWithUserAndWebId() throws Exception {
		User user = user("customer");

		new QuartzJobScheduler().runBackgroundTask(TestBackgroundTask.class, user, "web-1");

		ArgumentCaptor<org.quartz.JobDetail> detail = ArgumentCaptor.forClass(org.quartz.JobDetail.class);
		ArgumentCaptor<Trigger> trigger = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler).scheduleJob(detail.capture(), trigger.capture());
		assertSame(TestBackgroundTask.class, detail.getValue().getJobClass());
		assertThat(trigger.getValue().getJobDataMap().get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
		assertThat(trigger.getValue().getJobDataMap().get(AbstractWebContext.CONTEXT_NAME), is("web-1"));
	}

	@Test
	void runBackgroundTaskWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(org.quartz.JobDetail.class), any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();
		User currentUser = user("customer");

		assertThrows(DomainException.class,
				() -> quartzJobScheduler.runBackgroundTask(TestBackgroundTask.class, currentUser, "web-1"));
	}

	/** Confirms that a manual collection request schedules the production garbage-collection job. */
	@Test
	void runContentGarbageCollectorSchedulesInternalJob() throws Exception {
		new QuartzJobScheduler().runContentGarbageCollector();

		ArgumentCaptor<org.quartz.JobDetail> detail = ArgumentCaptor.forClass(org.quartz.JobDetail.class);
		ArgumentCaptor<Trigger> trigger = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler).scheduleJob(detail.capture(), trigger.capture());
		assertSame(ContentGarbageCollectionJob.class, detail.getValue().getJobClass());
		assertThat(trigger.getValue().getKey().getGroup(), is("INTERNAL"));
	}

	/** Confirms that Quartz failures from a manual collection request are exposed as domain failures. */
	@Test
	void runContentGarbageCollectorWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(org.quartz.JobDetail.class), any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, quartzJobScheduler::runContentGarbageCollector);
	}

	/** Confirms that startup registers garbage collection with the configured internal cron trigger. */
	@Test
	void scheduleInternalJobsRegistersContentGarbageCollectorCronTrigger() throws Exception {
		scheduleInternalJobs(true, Set.of());

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		ArgumentCaptor<Trigger> triggers = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler, atLeast(3)).scheduleJob(details.capture(), triggers.capture());
		for (int i = 0; i < details.getAllValues().size(); i++) {
			JobDetail detail = details.getAllValues().get(i);
			if (ContentGarbageCollectionJob.class.equals(detail.getJobClass())) {
				Trigger trigger = triggers.getAllValues().get(i);
				assertThat(detail.getKey(), is(new JobKey("CMS Garbage Collection", "INTERNAL")));
				assertThat(trigger.getKey(), is(new TriggerKey("CMS Garbage Collection Trigger", "INTERNAL")));
				assertThat(((CronTrigger) trigger).getCronExpression(), is(UtilImpl.CONTENT_GC_CRON));
				return;
			}
		}
		throw new AssertionError("Content garbage collection job was not scheduled");
	}

	/**
	 * Confirms that startup schedules the cockpit's job every minute when a customer has cockpit roles, giving it the
	 * customers worked out then (plan decision 67).
	 */
	@Test
	void scheduleInternalJobsSchedulesTheCockpitJobEveryMinuteWhenACustomerHasCockpitRoles() throws Exception {
		scheduleInternalJobs(true, Set.of("admin.BasicUser"));

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		ArgumentCaptor<Trigger> triggers = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler, atLeast(4)).scheduleJob(details.capture(), triggers.capture());
		int index = cockpitJobIndex(details.getAllValues());
		assertThat(details.getAllValues().get(index).getKey(), is(new JobKey("Cockpit Job", "INTERNAL")));
		assertThat(details.getAllValues().get(index).getJobDataMap().get(CockpitJob.CUSTOMER_NAMES), is(List.of("acme")));
		Trigger trigger = triggers.getAllValues().get(index);
		assertThat(trigger.getKey(), is(new TriggerKey("Cockpit Job Trigger", "INTERNAL")));
		assertThat(((CronTrigger) trigger).getCronExpression(), is("0 * * * * ?"));
	}

	/** Confirms that a cockpit job the scheduler cannot take is logged, and startup carries on. */
	@Test
	void scheduleInternalJobsCarriesOnWhenTheCockpitJobCannotBeScheduled() throws Exception {
		doThrow(new SchedulerException("refused")).when(scheduler).scheduleJob(
				org.mockito.ArgumentMatchers.argThat((JobDetail detail) -> (detail != null) && CockpitJob.class.equals(detail.getJobClass())),
				any(Trigger.class));

		scheduleInternalJobs(true, Set.of("admin.BasicUser"));

		verify(scheduler, atLeast(4)).scheduleJob(any(JobDetail.class), any(Trigger.class));
	}

	/** Confirms that no customer with cockpit roles means no cockpit job. */
	@Test
	void scheduleInternalJobsDoesNotScheduleTheCockpitJobWhenNoCustomerHasCockpitRoles() throws Exception {
		scheduleInternalJobs(true, Set.of());

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		verify(scheduler, atLeast(3)).scheduleJob(details.capture(), any(Trigger.class));
		assertThat(cockpitJobIndex(details.getAllValues()), is(-1));
	}

	/** Confirms that an instance that does not schedule jobs does not fire reminders either. */
	@Test
	void scheduleInternalJobsDoesNotScheduleTheCockpitJobWhenThisInstanceDoesNotScheduleJobs() throws Exception {
		scheduleInternalJobs(false, Set.of("admin.BasicUser"));

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		verify(scheduler, atLeast(3)).scheduleJob(details.capture(), any(Trigger.class));
		assertThat(cockpitJobIndex(details.getAllValues()), is(-1));
	}

	/**
	 * Confirms that startup schedules the stored agent task check once, now, when a customer has agent roles, giving it
	 * the customers worked out then (decision 12, fact 8).
	 */
	@Test
	void scheduleInternalJobsSchedulesTheStoredDefinitionCheckOnceWhenACustomerHasAgentRoles() throws Exception {
		scheduleInternalJobs(true, Set.of(), Set.of("admin.AgentUser"));

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		ArgumentCaptor<Trigger> triggers = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler, atLeast(4)).scheduleJob(details.capture(), triggers.capture());
		int index = jobIndex(details.getAllValues(), StoredDefinitionCheckJob.class);
		assertThat(index, is(not(-1)));
		JobDetail detail = details.getAllValues().get(index);
		assertThat(detail.getKey(), is(new JobKey("Stored Definition Check", "INTERNAL")));
		assertThat(detail.isDurable(), is(false));
		assertThat(detail.getJobDataMap().get(StoredDefinitionCheckJob.CUSTOMER_NAMES), is(List.of("acme")));
		Trigger trigger = triggers.getAllValues().get(index);
		assertThat(trigger.getKey(), is(new TriggerKey("Stored Definition Check trigger", "INTERNAL")));
		assertThat(trigger, is(instanceOf(SimpleTrigger.class)));
		assertThat(((SimpleTrigger) trigger).getRepeatCount(), is(0));
	}

	/** Confirms that a stored agent task check the scheduler cannot take is logged, and startup carries on. */
	@Test
	void scheduleInternalJobsCarriesOnWhenTheStoredDefinitionCheckCannotBeScheduled() throws Exception {
		doThrow(new SchedulerException("refused")).when(scheduler).scheduleJob(
				org.mockito.ArgumentMatchers.argThat((JobDetail detail) -> (detail != null) && StoredDefinitionCheckJob.class.equals(detail.getJobClass())),
				any(Trigger.class));

		scheduleInternalJobs(true, Set.of(), Set.of("admin.AgentUser"));

		verify(scheduler, atLeast(4)).scheduleJob(any(JobDetail.class), any(Trigger.class));
	}

	/** Confirms that no customer with agent roles means no stored agent task check, and no customer's tasks are read. */
	@Test
	void scheduleInternalJobsDoesNotScheduleTheStoredDefinitionCheckWhenNoCustomerHasAgentRoles() throws Exception {
		scheduleInternalJobs(true, Set.of(), Set.of());

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		verify(scheduler, atLeast(3)).scheduleJob(details.capture(), any(Trigger.class));
		assertThat(jobIndex(details.getAllValues(), StoredDefinitionCheckJob.class), is(-1));
	}

	/** Confirms that an instance that does not schedule jobs does not check stored agent tasks either (fact 8). */
	@Test
	void scheduleInternalJobsDoesNotScheduleTheStoredDefinitionCheckWhenThisInstanceDoesNotScheduleJobs() throws Exception {
		scheduleInternalJobs(false, Set.of(), Set.of("admin.AgentUser"));

		ArgumentCaptor<JobDetail> details = ArgumentCaptor.forClass(JobDetail.class);
		verify(scheduler, atLeast(3)).scheduleJob(details.capture(), any(Trigger.class));
		assertThat(jobIndex(details.getAllValues(), StoredDefinitionCheckJob.class), is(-1));
	}

	/**
	 * Runs the scheduler's internal job registration with one customer, "acme", that has the cockpit roles given and
	 * no agent roles.
	 */
	private static void scheduleInternalJobs(boolean jobScheduler, Set<String> cockpitRoles) throws Exception {
		scheduleInternalJobs(jobScheduler, cockpitRoles, Set.of());
	}

	/**
	 * Runs the scheduler's internal job registration with one customer, "acme", that has the cockpit and agent roles
	 * given.
	 */
	private static void scheduleInternalJobs(boolean jobScheduler, Set<String> cockpitRoles, Set<String> agentRoles) throws Exception {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		boolean originalJobScheduler = UtilImpl.JOB_SCHEDULER;
		String originalCustomer = UtilImpl.CUSTOMER;
		try {
			ProvidedRepository repository = mock(ProvidedRepository.class);
			CustomerImpl customer = mock(CustomerImpl.class);
			when(customer.getCockpitRoles()).thenReturn(cockpitRoles);
			when(customer.getAgentRoles()).thenReturn(agentRoles);
			when(repository.getAllCustomerNames()).thenReturn(List.of("acme"));
			when(repository.getCustomer("acme")).thenReturn(customer);
			ProvidedRepositoryFactory.set(repository);
			UtilImpl.JOB_SCHEDULER = jobScheduler;
			UtilImpl.CUSTOMER = null;

			Method method = QuartzJobScheduler.class.getDeclaredMethod("scheduleInternalJobs");
			method.setAccessible(true);
			method.invoke(null);
		}
		finally {
			ProvidedRepositoryFactory.set(originalRepository);
			UtilImpl.JOB_SCHEDULER = originalJobScheduler;
			UtilImpl.CUSTOMER = originalCustomer;
		}
	}

	/**
	 * Returns the index of the cockpit job among the job details scheduled, or -1 when it was not scheduled.
	 */
	private static int cockpitJobIndex(List<JobDetail> details) {
		return jobIndex(details, CockpitJob.class);
	}

	/**
	 * Returns the index of a job class among the job details scheduled, or -1 when it was not scheduled.
	 */
	private static int jobIndex(List<JobDetail> details, Class<?> jobClass) {
		for (int i = 0, l = details.size(); i < l; i++) {
			if (jobClass.equals(details.get(i).getJobClass())) {
				return i;
			}
		}
		return -1;
	}

	@Test
	void scheduleJobSkipsWhenEndTimeHasPassed() throws Exception {
		JobSchedule schedule = new JobSchedule();
		schedule.setUuid("schedule-id");
		schedule.setJobName("mod.job");
		schedule.setCronExpression("0 0 12 * * ?");
		schedule.setStartTime(new Date(System.currentTimeMillis() - 120_000L));
		schedule.setEndTime(new Date(System.currentTimeMillis() - 60_000L));
		JobMetaData job = job("mod", "job", "Display");
		Module module = mock(Module.class);
		when(module.getJob("job")).thenReturn(job);
		User user = user("customer");
		when(user.getCustomer().getModule("mod")).thenReturn(module);

		new QuartzJobScheduler().scheduleJob(schedule, user);

		verify(scheduler, never()).scheduleJob(any(Trigger.class));
	}

	@Test
	void scheduleJobSkipsWhenEndTimeHasPassedAndThereIsNoStartTime() throws Exception {
		JobSchedule schedule = new JobSchedule();
		schedule.setUuid("schedule-id");
		schedule.setJobName("mod.job");
		schedule.setCronExpression("0 0 12 * * ?");
		schedule.setEndTime(new Date(System.currentTimeMillis() - 60_000L));
		JobMetaData job = job("mod", "job", "Display");
		Module module = mock(Module.class);
		when(module.getJob("job")).thenReturn(job);
		User user = user("customer");
		when(user.getCustomer().getModule("mod")).thenReturn(module);
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertDoesNotThrow(() -> quartzJobScheduler.scheduleJob(schedule, user));

		verify(scheduler, never()).scheduleJob(any(Trigger.class));
	}

	@Test
	void scheduleReportSkipsWhenEndTimeHasPassedAndThereIsNoStartTime() throws Exception {
		JobSchedule schedule = new JobSchedule();
		schedule.setUuid("report-id");
		schedule.setJobName("Report Sales");
		schedule.setCronExpression("0 0 12 * * ?");
		schedule.setEndTime(new Date(System.currentTimeMillis() - 60_000L));
		User user = user("customer");
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertDoesNotThrow(() -> quartzJobScheduler.scheduleReport(schedule, user));

		verify(scheduler, never()).scheduleJob(any(JobDetail.class), any(Trigger.class));
	}

	@Test
	void unscheduleJobDelegatesToQuartz() throws Exception {
		new QuartzJobScheduler().unscheduleJob("uuid", "customer");

		verify(scheduler).unscheduleJob(new TriggerKey("uuid", "customer"));
	}

	@Test
	void unscheduleJobWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).unscheduleJob(any(TriggerKey.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, () -> quartzJobScheduler.unscheduleJob("uuid", "customer"));
	}

	@Test
	void unscheduleReportDoesNothingWhenSchedulerIsNull() throws Exception {
		setScheduler(null);

		new QuartzJobScheduler().unscheduleReport("uuid", "customer");

		verify(scheduler, never()).unscheduleJob(any(TriggerKey.class));
	}

	@Test
	void unscheduleReportDelegatesToQuartz() throws Exception {
		new QuartzJobScheduler().unscheduleReport("uuid", "customer");

		verify(scheduler).unscheduleJob(new TriggerKey("uuid", "customer"));
	}

	@Test
	void unscheduleReportWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).unscheduleJob(any(TriggerKey.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, () -> quartzJobScheduler.unscheduleReport("uuid", "customer"));
	}

	@Test
	void cancelJobDelegatesToQuartzInterrupt() throws Exception {
		when(scheduler.interrupt("instance")).thenReturn(true);

		assertThat(new QuartzJobScheduler().cancelJob("instance"), is(true));
	}

	@Test
	void cancelJobWrapsUnableToInterruptException() throws Exception {
		doThrow(new UnableToInterruptJobException("nope")).when(scheduler).interrupt("instance");
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, () -> quartzJobScheduler.cancelJob("instance"));
	}

	/**
	 * Validating the metadata schedules the validation and, where the instance schedules jobs, the expression scan
	 * after an upgrade, both as internal one-shot jobs.
	 */
	@Test
	void validateMetaDataSchedulesInternalJobs() throws Exception {
		new QuartzJobScheduler().validateMetaData();

		ArgumentCaptor<org.quartz.JobDetail> detail = ArgumentCaptor.forClass(org.quartz.JobDetail.class);
		ArgumentCaptor<Trigger> trigger = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler, times(2)).scheduleJob(detail.capture(), trigger.capture());
		List<org.quartz.JobDetail> details = detail.getAllValues();
		List<Trigger> triggers = trigger.getAllValues();
		assertSame(ValidateMetaDataJob.class, details.get(0).getJobClass());
		assertSame(ExpressionScanJob.AfterUpgrade.class, details.get(1).getJobClass());
		assertThat(triggers.get(0).getKey().getGroup(), is("INTERNAL"));
		assertThat(triggers.get(1).getKey().getGroup(), is("INTERNAL"));
	}

	/**
	 * An instance that does not schedule jobs validates the metadata but does not scan the stored expressions.
	 */
	@Test
	void validateMetaDataDoesNotScanWithoutTheJobScheduler() throws Exception {
		boolean jobScheduler = UtilImpl.JOB_SCHEDULER;
		UtilImpl.JOB_SCHEDULER = false;
		try {
			new QuartzJobScheduler().validateMetaData();
		}
		finally {
			UtilImpl.JOB_SCHEDULER = jobScheduler;
		}

		ArgumentCaptor<org.quartz.JobDetail> detail = ArgumentCaptor.forClass(org.quartz.JobDetail.class);
		verify(scheduler).scheduleJob(detail.capture(), any(Trigger.class));
		assertSame(ValidateMetaDataJob.class, detail.getValue().getJobClass());
	}

	/**
	 * A failure to schedule the expression scan fails, naming it.
	 */
	@Test
	void validateMetaDataWrapsTheExpressionScanSchedulerException() throws Exception {
		when(scheduler.scheduleJob(any(org.quartz.JobDetail.class), any(Trigger.class))).thenReturn(null).thenThrow(new SchedulerException("boom"));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		IllegalStateException thrown = assertThrows(IllegalStateException.class, quartzJobScheduler::validateMetaData);
		assertThat(thrown.getMessage(), is("Could not schedule the expression scan after an upgrade"));
	}

	@Test
	void validateMetaDataWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(org.quartz.JobDetail.class), any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(IllegalStateException.class, quartzJobScheduler::validateMetaData);
	}

	@Test
	void shutdownCancelsRunningSkyveJobsAndStopsScheduler() throws Exception {
		JobExecutionContext context = mock(JobExecutionContext.class);
		TestQuartzJob job = new TestQuartzJob();
		when(context.getJobInstance()).thenReturn(job);
		when(context.getFireInstanceId()).thenReturn("fire-id");
		when(scheduler.getCurrentlyExecutingJobs()).thenReturn(java.util.List.of(context));
		when(scheduler.interrupt("fire-id")).thenReturn(true);

		new QuartzJobScheduler().shutdown();

		verify(scheduler).interrupt("fire-id");
		verify(scheduler).shutdown();
	}

	@Test
	void shutdownStillStopsSchedulerWhenRunningJobsCannotBeRead() throws Exception {
		when(scheduler.getCurrentlyExecutingJobs()).thenThrow(new SchedulerException("boom"));

		new QuartzJobScheduler().shutdown();

		verify(scheduler).shutdown();
	}

	@Test
	void getCustomerRunningJobsReturnsOnlySkyveJobsForCurrentCustomer() throws Exception {
		User currentUser = user("customer");
		bindPersistenceWithUser(currentUser);
		TestQuartzJob customerJob = new TestQuartzJob();
		customerJob.setDisplayName("Customer Job");
		customerJob.setPercentComplete(42);
		customerJob.getLog().add("running");
		JobExecutionContext matchingContext = context(customerJob, "customer", "fire-1", currentUser);
		JobExecutionContext otherCustomerContext = context(new TestQuartzJob(), "other", "fire-2", currentUser);
		JobExecutionContext nonSkyveContext = mock(JobExecutionContext.class);
		org.quartz.Job nonSkyveJob = mock(org.quartz.Job.class);
		when(nonSkyveContext.getJobInstance()).thenReturn(nonSkyveJob);
		when(scheduler.getCurrentlyExecutingJobs()).thenReturn(List.of(matchingContext, otherCustomerContext, nonSkyveContext));

		List<JobDescription> result = new QuartzJobScheduler().getCustomerRunningJobs();

		assertThat(result.size(), is(1));
		JobDescription description = result.get(0);
		assertThat(description.getUser(), is(sameInstance(currentUser)));
		assertThat(description.getName(), is("Customer Job"));
		assertThat(description.getPercentComplete(), is(42));
		assertThat(description.getLogging(), is("running\n"));
		assertThat(description.getInstanceId(), is("fire-1"));
	}

	@Test
	void getCustomerRunningJobsWrapsSchedulerException() throws Exception {
		bindPersistenceWithUser(user("customer"));
		when(scheduler.getCurrentlyExecutingJobs()).thenThrow(new SchedulerException("boom"));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, quartzJobScheduler::getCustomerRunningJobs);
	}

	@Test
	void preRestorePausesInternalJobsAndUnschedulesCustomerTriggers() throws Exception {
		boolean originalJobScheduler = UtilImpl.JOB_SCHEDULER;
		try {
			UtilImpl.JOB_SCHEDULER = true;
			bindPersistenceWithUser(user("customer"));
			when(scheduler.getCurrentlyExecutingJobs()).thenReturn(Collections.emptyList());
			when(scheduler.getTriggerKeys(any(GroupMatcher.class))).thenReturn(Set.of(new TriggerKey("job-1", "customer")));

			new QuartzJobScheduler().preRestore();

			verify(scheduler).pauseJobs(jobGroupMatcher("INTERNAL"));
			verify(scheduler).getTriggerKeys(triggerGroupMatcher("customer"));
			verify(scheduler).unscheduleJobs(List.of(new TriggerKey("job-1", "customer")));
		}
		finally {
			UtilImpl.JOB_SCHEDULER = originalJobScheduler;
		}
	}

	@Test
	void preRestoreThrowsValidationExceptionWhenCustomerOrInternalJobIsRunning() throws Exception {
		User user = user("customer");
		bindPersistenceWithUser(user);
		JobExecutionContext context = context(new TestQuartzJob(), "INTERNAL", "fire-1", user);
		when(scheduler.getCurrentlyExecutingJobs()).thenReturn(List.of(context));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(ValidationException.class, quartzJobScheduler::preRestore);
	}

	@Test
	void preRestoreWrapsSchedulerException() throws Exception {
		bindPersistenceWithUser(user("customer"));
		when(scheduler.getCurrentlyExecutingJobs()).thenThrow(new SchedulerException("boom"));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, quartzJobScheduler::preRestore);
	}

	@Test
	void runRestoreJobSchedulesRestoreJobWithCurrentUserAndOptions() throws Exception {
		User user = user("customer");
		bindPersistenceWithUser(user);
		Bean options = mock(Bean.class);

		new QuartzJobScheduler().runRestoreJob(options);

		ArgumentCaptor<org.quartz.JobDetail> detail = ArgumentCaptor.forClass(org.quartz.JobDetail.class);
		ArgumentCaptor<Trigger> trigger = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler).scheduleJob(detail.capture(), trigger.capture());
		assertSame(RestoreJob.class, detail.getValue().getJobClass());
		assertThat(detail.getValue().getKey().getGroup(), is("customer"));
		assertThat(trigger.getValue().getKey().getGroup(), is("customer"));
		assertThat(trigger.getValue().getJobDataMap().get(AbstractSkyveJob.DISPLAY_NAME_JOB_PARAMETER_KEY), is(RestoreJob.class.getSimpleName()));
		assertThat(trigger.getValue().getJobDataMap().get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
		assertThat(trigger.getValue().getJobDataMap().get(AbstractSkyveJob.BEAN_JOB_PARAMETER_KEY), is(sameInstance(options)));
	}

	@Test
	void runRestoreJobWrapsSchedulerException() throws Exception {
		bindPersistenceWithUser(user("customer"));
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(org.quartz.JobDetail.class), any(Trigger.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();
		Bean options = mock(Bean.class);

		assertThrows(DomainException.class, () -> quartzJobScheduler.runRestoreJob(options));
	}

	@Test
	void scheduleReportAddsUserAndDynamicReportBeanToTriggerData() throws Exception {
		User user = user("customer");
		JobDetail detail = reportDetail("report-id", "customer", "Report Sales");
		Trigger trigger = reportTrigger(detail, "report-id", "customer");

		invokeScheduleReport(detail, user, trigger);

		ArgumentCaptor<JobDetail> scheduledDetail = ArgumentCaptor.forClass(JobDetail.class);
		ArgumentCaptor<Trigger> scheduledTrigger = ArgumentCaptor.forClass(Trigger.class);
		verify(scheduler).scheduleJob(scheduledDetail.capture(), scheduledTrigger.capture());
		assertThat(scheduledDetail.getValue(), is(sameInstance(detail)));
		JobDataMap dataMap = scheduledTrigger.getValue().getJobDataMap();
		assertThat(dataMap.get(AbstractSkyveJob.DISPLAY_NAME_JOB_PARAMETER_KEY), is("Report Sales"));
		assertThat(dataMap.get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
		DynamicBean parameter = (DynamicBean) dataMap.get(AbstractSkyveJob.BEAN_JOB_PARAMETER_KEY);
		assertThat(parameter.getBizModule(), is(AppConstants.ADMIN_MODULE_NAME));
		assertThat(parameter.getBizDocument(), is(AppConstants.REPORT_TEMPLATE_DOCUMENT_NAME));
		assertThat(parameter.getBizId(), is("report-id"));
	}

	@Test
	void scheduleReportSkipsExpiredTriggerButStillPopulatesJobData() throws Exception {
		User user = user("customer");
		JobDetail detail = reportDetail("report-id", "customer", "Report Sales");
		Trigger expired = TriggerBuilder.newTrigger()
										.withIdentity("report-id", "customer")
										.forJob(detail)
										.startAt(new Date(946_684_800_000L))
										.endAt(new Date(946_684_860_000L))
										.build();

		invokeScheduleReport(detail, user, expired);

		verify(scheduler, never()).scheduleJob(any(JobDetail.class), any(Trigger.class));
		assertThat(expired.getJobDataMap().get(AbstractSkyveJob.DISPLAY_NAME_JOB_PARAMETER_KEY), is("Report Sales"));
		assertThat(expired.getJobDataMap().get(AbstractSkyveJob.USER_JOB_PARAMETER_KEY), is(sameInstance(user)));
		assertThat(((DynamicBean) expired.getJobDataMap().get(AbstractSkyveJob.BEAN_JOB_PARAMETER_KEY)).getBizId(), is("report-id"));
	}

	@Test
	void scheduleReportConvertsDuplicateTriggerToValidationException() throws Exception {
		doThrow(new ObjectAlreadyExistsException("duplicate")).when(scheduler).scheduleJob(any(JobDetail.class), any(Trigger.class));
		// the report's name, in the job's description, is an administrator's, shown escaped in the message's markup
		JobDetail detail = reportDetail("report-id", "customer", "Report <b>Sales</b>");
		User currentUser = user("customer");
		Trigger trigger = reportTrigger(detail, "report-id", "customer");

		ValidationException e = assertThrows(ValidationException.class,
												() -> invokeScheduleReport(detail, currentUser, trigger));
		assertThat(e.getMessages().get(0).getText(),
					is("You are already running job Report &lt;b&gt;Sales&lt;/b&gt;.  Look in the jobs list for more information."));
	}

	@Test
	void scheduleReportWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).scheduleJob(any(JobDetail.class), any(Trigger.class));
		JobDetail detail = reportDetail("report-id", "customer", "Report Sales");
		User currentUser = user("customer");
		Trigger trigger = reportTrigger(detail, "report-id", "customer");

		assertThrows(DomainException.class,
				() -> invokeScheduleReport(detail, currentUser, trigger));
	}

	@Test
	void postRestoreAlwaysResumesInternalJobs() throws Exception {
		boolean originalJobScheduler = UtilImpl.JOB_SCHEDULER;
		try {
			UtilImpl.JOB_SCHEDULER = false;

			new QuartzJobScheduler().postRestore(true);

			verify(scheduler).resumeJobs(jobGroupMatcher("INTERNAL"));
		}
		finally {
			UtilImpl.JOB_SCHEDULER = originalJobScheduler;
		}
	}

	@Test
	void postRestoreRefreshesScheduledJobsAndReportsWhenRestoreSucceeded() throws Exception {
		boolean originalJobScheduler = UtilImpl.JOB_SCHEDULER;
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.retrieveAllScheduledJobsForAllCustomers()).thenReturn(List.of());
		when(repository.retrieveAllScheduledReportsForAllCustomers()).thenReturn(List.of());
		try {
			UtilImpl.JOB_SCHEDULER = true;
			ProvidedRepositoryFactory.set(repository);

			new QuartzJobScheduler().postRestore(true);

			verify(scheduler).resumeJobs(jobGroupMatcher("INTERNAL"));
			verify(repository).retrieveAllScheduledJobsForAllCustomers();
			verify(repository).retrieveAllScheduledReportsForAllCustomers();
		}
		finally {
			UtilImpl.JOB_SCHEDULER = originalJobScheduler;
			ProvidedRepositoryFactory.set(originalRepository);
		}
	}

	@Test
	void postRestoreWrapsSchedulerException() throws Exception {
		doThrow(new SchedulerException("boom")).when(scheduler).resumeJobs(any(GroupMatcher.class));
		QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();

		assertThrows(DomainException.class, () -> quartzJobScheduler.postRestore(false));
	}

	@Test
	void startupAddsTheRepositoryModuleJobsAndFailsWhenAJobClassCannotBeLoaded() throws Exception {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		Module module = mock(Module.class);
		JobMetaData job = job("mod", "missing", "Missing");
		when(job.getClassName()).thenReturn("org.skyve.impl.job.NoSuchJob");
		when(repository.getAllVanillaModuleNames()).thenReturn(List.of("mod"));
		when(repository.getModule(null, "mod")).thenReturn(module);
		when(module.getJobs()).thenReturn(List.of(job));
		try {
			ProvidedRepositoryFactory.set(repository);

			// the unloadable job class stops startup before any internal jobs are scheduled
			QuartzJobScheduler quartzJobScheduler = new QuartzJobScheduler();
			IllegalStateException e = assertThrows(IllegalStateException.class, quartzJobScheduler::startup);

			assertThat(e.getMessage(), is("Could not schedule jobs"));
			assertThat(e.getCause() instanceof ClassNotFoundException, is(true));
			verify(repository).getModule(null, "mod");
		}
		finally {
			// startup() started a real scheduler before it failed
			Scheduler started = getScheduler();
			if ((started != null) && (started != scheduler)) {
				started.shutdown();
			}
			ProvidedRepositoryFactory.set(originalRepository);
		}
	}

	private static Trigger scheduledTrigger() throws Exception {
		ArgumentCaptor<Trigger> trigger = ArgumentCaptor.forClass(Trigger.class);
		verify(getScheduler()).scheduleJob(trigger.capture());
		return trigger.getValue();
	}

	private static JobDetail reportDetail(String name, String group, String description) {
		return JobBuilder.newJob(TestQuartzJob.class)
							.withIdentity(name, group)
							.withDescription(description)
							.build();
	}

	private static Trigger reportTrigger(JobDetail detail, String name, String group) {
		return TriggerBuilder.newTrigger()
								.withIdentity(name, group)
								.forJob(detail)
								.withSchedule(CronScheduleBuilder.cronSchedule("0 0 12 * * ?"))
								.build();
	}

	private static void invokeScheduleReport(JobDetail detail, User user, Trigger trigger) throws Exception {
		Method method = QuartzJobScheduler.class.getDeclaredMethod("scheduleReport", JobDetail.class, User.class, Trigger.class);
		method.setAccessible(true);
		try {
			method.invoke(null, detail, user, trigger);
		}
		catch (InvocationTargetException e) {
			Throwable cause = e.getCause();
			if (cause instanceof RuntimeException runtimeException) {
				throw runtimeException;
			}
			if (cause instanceof Error error) {
				throw error;
			}
			throw e;
		}
	}

	private static JobMetaData job(String moduleName, String jobName, String displayName) {
		JobMetaData result = mock(JobMetaData.class);
		when(result.getOwningModuleName()).thenReturn(moduleName);
		when(result.getName()).thenReturn(jobName);
		when(result.getLocalisedDisplayName()).thenReturn(displayName);
		return result;
	}

	private static User user(String customerName) {
		Customer customer = mock(Customer.class);
		when(customer.getName()).thenReturn(customerName);
		User result = mock(User.class);
		when(result.getCustomer()).thenReturn(customer);
		return result;
	}

	private static JobExecutionContext context(AbstractSkyveJob job, String triggerGroup, String fireInstanceId, User user) {
		Trigger trigger = mock(Trigger.class);
		when(trigger.getKey()).thenReturn(new TriggerKey("trigger", triggerGroup));
		JobDataMap dataMap = new JobDataMap();
		dataMap.put(AbstractSkyveJob.USER_JOB_PARAMETER_KEY, user);
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getJobInstance()).thenReturn(job);
		when(context.getTrigger()).thenReturn(trigger);
		when(context.getMergedJobDataMap()).thenReturn(dataMap);
		when(context.getFireInstanceId()).thenReturn(fireInstanceId);
		return context;
	}

	private static GroupMatcher<JobKey> jobGroupMatcher(String expectedGroup) {
		return org.mockito.ArgumentMatchers.argThat((ArgumentMatcher<GroupMatcher<JobKey>>) matcher -> matcher != null && expectedGroup.equals(matcher.getCompareToValue()));
	}

	private static GroupMatcher<TriggerKey> triggerGroupMatcher(String expectedGroup) {
		return org.mockito.ArgumentMatchers.argThat((ArgumentMatcher<GroupMatcher<TriggerKey>>) matcher -> matcher != null && expectedGroup.equals(matcher.getCompareToValue()));
	}

	private static void bindPersistenceWithUser(User user) throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		when(persistence.getUser()).thenReturn(user);
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		@SuppressWarnings("unchecked")
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.set(persistence);
	}

	private static void unbindPersistenceFromThread() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		@SuppressWarnings("unchecked")
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.remove();
	}

	private static Scheduler getScheduler() throws Exception {
		Field field = schedulerField();
		return (Scheduler) field.get(null);
	}

	private static void setScheduler(Scheduler value) throws Exception {
		Field field = schedulerField();
		field.set(null, value);
	}

	private static Field schedulerField() throws NoSuchFieldException {
		Field field = QuartzJobScheduler.class.getDeclaredField("JOB_SCHEDULER");
		field.setAccessible(true);
		return field;
	}

	public static final class TestBackgroundTask extends ViewBackgroundTask<Bean> {
		@Override
		public void execute(Bean bean) {
			// no-op
		}
	}

	public static final class TestQuartzJob extends AbstractSkyveJob {
		@Override
		public void execute() {
			// no-op
		}

		@Override
		public void execute(org.skyve.job.Job job) {
			// no-op
		}

		@Override
		public String cancel() {
			return null;
		}

		@Override
		public boolean shouldRollbackOnCancel() {
			return false;
		}

		@Override
		public boolean shouldBeSilent() {
			return true;
		}
	}

}
