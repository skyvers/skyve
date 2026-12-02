package org.skyve.impl.job;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;

import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.mockito.ArgumentCaptor;
import org.quartz.JobDetail;
import org.quartz.Scheduler;
import org.quartz.Trigger;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;

/** Ensures the scheduler starts content exactly on the path that did not bootstrap it. */
public class BootstrapContentStartupTest {
	private final String originalEnvironment = UtilImpl.ENVIRONMENT_IDENTIFIER;
	private final String originalBootstrapCustomer = UtilImpl.BOOTSTRAP_CUSTOMER;
	private final String originalGcCron = UtilImpl.CONTENT_GC_CRON;
	private final String originalEvictCron = UtilImpl.STATE_EVICT_CRON;
	private final ArchiveConfig originalArchiveConfig = UtilImpl.ARCHIVE_CONFIG;
	private Field schedulerField;
	private Object originalScheduler;
	private Scheduler scheduler;

	@Before
	public void setUp() throws Exception {
		schedulerField = QuartzJobScheduler.class.getDeclaredField("JOB_SCHEDULER");
		schedulerField.setAccessible(true);
		originalScheduler = schedulerField.get(null);
		scheduler = mock(Scheduler.class);
		schedulerField.set(null, scheduler);
		UtilImpl.CONTENT_GC_CRON = "0 0 0 * * ?";
		UtilImpl.STATE_EVICT_CRON = null;
		UtilImpl.ARCHIVE_CONFIG = ArchiveConfig.DISABLED;
	}

	@After
	public void tearDown() throws Exception {
		schedulerField.set(null, originalScheduler);
		UtilImpl.ENVIRONMENT_IDENTIFIER = originalEnvironment;
		UtilImpl.BOOTSTRAP_CUSTOMER = originalBootstrapCustomer;
		UtilImpl.CONTENT_GC_CRON = originalGcCron;
		UtilImpl.STATE_EVICT_CRON = originalEvictCron;
		UtilImpl.ARCHIVE_CONFIG = originalArchiveConfig;
	}

	@Test
	public void configuredDevelopmentBootstrapDoesNotRestartContent() throws Exception {
		assertContentStartupJobs("development", "demo", 0);
	}

	@Test
	public void developmentWithoutBootstrapStillStartsContent() throws Exception {
		assertContentStartupJobs("development", null, 1);
	}

	@Test
	public void productionStillStartsContentDespiteBootstrapConfiguration() throws Exception {
		assertContentStartupJobs(null, "demo", 1);
	}

	@Test
	public void productionWithoutBootstrapStillStartsContent() throws Exception {
		assertContentStartupJobs(null, null, 1);
	}

	private void assertContentStartupJobs(String environment, String customer, long expected) throws Exception {
		UtilImpl.ENVIRONMENT_IDENTIFIER = environment;
		UtilImpl.BOOTSTRAP_CUSTOMER = customer;
		Method method = QuartzJobScheduler.class.getDeclaredMethod("scheduleInternalJobs");
		method.setAccessible(true);
		method.invoke(null);

		ArgumentCaptor<JobDetail> jobs = ArgumentCaptor.forClass(JobDetail.class);
		verify(scheduler, atLeastOnce()).scheduleJob(jobs.capture(), any(Trigger.class));
		List<JobDetail> scheduled = jobs.getAllValues();
		assertEquals(expected, scheduled.stream().filter(j -> j.getJobClass() == ContentStartupJob.class).count());
		assertTrue(scheduled.stream().anyMatch(j -> j.getJobClass() == LoadBrowsCapJob.class));
		assertTrue(scheduled.stream().anyMatch(j -> j.getJobClass() == ContentGarbageCollectionJob.class));
	}
}
