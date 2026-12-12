package modules.admin.ControlPanel.actions;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.job.JobSchedulerStaticSingleton;
import org.skyve.impl.job.MockJobScheduler;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.Util;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.ControlPanel.ControlPanelExtension;
import modules.admin.domain.AdminDocument;
import util.AbstractH2Test;

/**
 * Tests the Control Panel's {@link ScanExpressions} action: it runs the expression scan job as the user, says so,
 * and is never offered to an agent.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class ScanExpressionsH2Test extends AbstractH2Test {
	/**
	 * A job scheduler that records the one-shot jobs it is asked to run.
	 */
	private static final class RecordingJobScheduler extends MockJobScheduler {
		/** The jobs run. */
		final List<JobMetaData> jobs = new ArrayList<>();
		/** The users the jobs run as. */
		final List<User> users = new ArrayList<>();

		@Override
		public void runOneShotJob(@Nonnull JobMetaData job, @Nullable Bean parameter, @Nonnull User user) {
			jobs.add(job);
			users.add(user);
		}
	}

	@AfterEach
	void restoreTheScheduler() {
		JobSchedulerStaticSingleton.set(new MockJobScheduler());
	}

	@Test
	void itRunsTheScanJobAsTheUser() {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		JobSchedulerStaticSingleton.set(scheduler);
		ControlPanelExtension bean = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTROL_PANEL);
		WebContext webContext = mock(WebContext.class);
		ScanExpressions action = new ScanExpressions();

		assertSame(bean, action.execute(bean, webContext).getBean());

		String started = Util.nullSafeI18n(ScanExpressions.STARTED_KEY);
		verify(webContext).growl(MessageSeverity.info, started);
		assertAll(() -> assertEquals(1, scheduler.jobs.size()),
					() -> assertEquals("jExpressionScan", scheduler.jobs.get(0).getName()),
					() -> assertEquals("org.skyve.impl.job.ExpressionScanJob", scheduler.jobs.get(0).getClassName()),
					() -> assertSame(CORE.getUser(), scheduler.users.get(0)),
					() -> assertEquals(AgentPolicy.never, action.getAgentPolicy()),
					() -> assertNotEquals(ScanExpressions.STARTED_KEY, started, "the growl is translated"));
	}

	@Test
	void itRunsTheScanJobWithNoWebContext() {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		JobSchedulerStaticSingleton.set(scheduler);
		ControlPanelExtension bean = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTROL_PANEL);

		new ScanExpressions().execute(bean, null);

		assertEquals(List.of("jExpressionScan"), scheduler.jobs.stream().map(JobMetaData::getName).toList());
	}
}
