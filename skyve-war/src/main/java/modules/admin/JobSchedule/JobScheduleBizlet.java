package modules.admin.JobSchedule;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.DateTime;
import org.skyve.job.JobScheduler;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.module.Module;
import org.skyve.util.Binder;

import jakarta.inject.Inject;
import modules.admin.User.UserService;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.JobSchedule;

/**
 * Provides schedule-editor Bizlet behaviour for job scheduling in admin.
 * <p>
 * The bizlet translates between UI selector fields and Quartz cron expressions,
 * manages scheduler side-effects on save/delete, and validates schedule selections.
 */
public class JobScheduleBizlet extends Bizlet<JobScheduleExtension> {
	private static final String ALL_CODE = "*";
	private static final Integer ALL_CODE_SPEC = Integer.valueOf(99);
	private static final String SELECTED_CODE = "X";
	private static final String LAST_DAY_CODE = "L";
	private static final String LAST_WEEK_DAY_CODE = "LW";
	private static final String ANY_CODE = "?";
	private static final Integer ANY_CODE_SPEC = Integer.valueOf(98);
	private static final String MINUTE_PREFIX = "minute";
	private static final String HOUR_PREFIX = "hour";
	private static final String DAY_PREFIX = "day";
	private static final String MONTH_PREFIX = "month";
	private static final String WEEKDAY_PREFIX = "weekday";

	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient UserService userService;

	/**
	 * Initialises new schedule beans with wildcard selections.
	 *
	 * @param bean
	 *        the new schedule bean
	 * @return the same bean with default selector codes applied
	 * @throws Exception
	 *         if initialisation fails
	 */
	@Override
	public JobScheduleExtension newInstance(JobScheduleExtension bean) throws Exception {
		bean.setAllMinutes(ALL_CODE);
		bean.setAllHours(ALL_CODE);
		bean.setAllDays(ALL_CODE);
		bean.setAllMonths(ALL_CODE);
		bean.setAllWeekdays(ALL_CODE);

		return bean;
	}

	/**
	 * Returns selector options for all/selected schedule dimensions.
	 *
	 * @param attributeName
	 *        the attribute requesting domain values
	 * @return selector values for supported dimensions, otherwise {@code null}
	 * @throws Exception
	 *         if resolution fails
	 */
	@Override
	public List<DomainValue> getConstantDomainValues(String attributeName)
			throws Exception {
		List<DomainValue> result = null;

		if (JobSchedule.allMinutesPropertyName.equals(attributeName) ||
				JobSchedule.allHoursPropertyName.equals(attributeName) ||
				JobSchedule.allMonthsPropertyName.equals(attributeName) ||
				JobSchedule.allWeekdaysPropertyName.equals(attributeName)) {
			result = new ArrayList<>(2);
			result.add(new DomainValue(ALL_CODE, "All"));
			result.add(new DomainValue(SELECTED_CODE, "Selected"));
		} else if (JobSchedule.allDaysPropertyName.equals(attributeName)) {
			result = new ArrayList<>(4);
			result.add(new DomainValue(ALL_CODE, "All"));
			result.add(new DomainValue(LAST_DAY_CODE, "Last Day"));
			result.add(new DomainValue(LAST_WEEK_DAY_CODE, "Last Week Day"));
			result.add(new DomainValue(SELECTED_CODE, "Selected"));
		}

		return result;
	}

	/**
	 * Returns available schedulable job names grouped by module.
	 *
	 * @param attributeName
	 *        the attribute requesting variant values
	 * @return job-name values for {@link JobSchedule#jobNamePropertyName}
	 * @throws Exception
	 *         if metadata traversal fails
	 */
	@Override
	public List<DomainValue> getVariantDomainValues(String attributeName)
			throws Exception {
		List<DomainValue> result = new ArrayList<>();

		if (JobSchedule.jobNamePropertyName.equals(attributeName)) {
			Customer customer = CORE.getUser().getCustomer();

			for (Module module : customer.getModules()) {
				for (JobMetaData job : module.getJobs()) {
					StringBuilder sb = new StringBuilder(128);
					StringBuilder sbDisplay = new StringBuilder(128);
					sb.append(module.getName()).append('.').append(job.getName());
					sbDisplay.append(module.getName()).append(" - ").append(job.getLocalisedDisplayName());
					result.add(new DomainValue(sb.toString(), sbDisplay.toString()));
				}
			}
		}

		return result;
	}

	/**
	 * Populates UI selector booleans from the persisted cron expression.
	 *
	 * @param bean
	 *        the schedule bean being loaded
	 * @throws Exception
	 *         if cron parsing fails
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void postLoad(JobScheduleExtension bean) throws Exception {
		JobCronExpression expression = new JobCronExpression(bean.getCronExpression());

		Set<Integer> minutes = expression.getMinutes();
		Set<Integer> hours = expression.getHours();
		Set<Integer> days = expression.getDaysOfMonth();
		Set<Integer> months = expression.getMonths();
		Set<Integer> weekdays = expression.getDaysOfWeek();

		if (minutes.contains(ALL_CODE_SPEC)) {
			bean.setAllMinutes(ALL_CODE);
		} else {
			bean.setAllMinutes(SELECTED_CODE);
			for (int i = 0, l = 60; i < l; i++) {
				Binder.set(bean, MINUTE_PREFIX + i, minutes.contains(Integer.valueOf(i)) ? Boolean.TRUE : Boolean.FALSE);
			}
		}

		if (hours.contains(ALL_CODE_SPEC)) {
			bean.setAllHours(ALL_CODE);
		} else {
			bean.setAllHours(SELECTED_CODE);
			for (int i = 0, l = 24; i < l; i++) {
				Binder.set(bean, HOUR_PREFIX + i, hours.contains(Integer.valueOf(i)) ? Boolean.TRUE : Boolean.FALSE);
			}
		}

		if (days.contains(ALL_CODE_SPEC) || days.contains(ANY_CODE_SPEC)) {
			bean.setAllDays(ALL_CODE);
		} else if (expression.getLastDayOfMonth()) {
			if (expression.getNearestWeekday()) {
				bean.setAllDays(LAST_WEEK_DAY_CODE);
			} else {
				bean.setAllDays(LAST_DAY_CODE);
			}
		} else {
			bean.setAllDays(SELECTED_CODE);
			for (int i = 1, l = 32; i < l; i++) {
				Binder.set(bean, DAY_PREFIX + i, days.contains(Integer.valueOf(i)) ? Boolean.TRUE : Boolean.FALSE);
			}
		}

		if (months.contains(ALL_CODE_SPEC)) {
			bean.setAllMonths(ALL_CODE);
		} else {
			bean.setAllMonths(SELECTED_CODE);
			for (int i = 1, l = 13; i < l; i++) {
				Binder.set(bean, MONTH_PREFIX + i, months.contains(Integer.valueOf(i)) ? Boolean.TRUE : Boolean.FALSE);
			}
		}

		if (weekdays.contains(ALL_CODE_SPEC) || weekdays.contains(ANY_CODE_SPEC)) {
			bean.setAllWeekdays(ALL_CODE);
		} else {
			bean.setAllWeekdays(SELECTED_CODE);
			for (int i = 1, l = 8; i < l; i++) {
				Binder.set(bean, WEEKDAY_PREFIX + i, weekdays.contains(Integer.valueOf(i)) ? Boolean.TRUE : Boolean.FALSE);
			}
		}
	}

	/**
	 * Refuses an enabled schedule whose run as user is inactive, since the scheduler cannot run a job as them,
	 * then builds and stores the cron expression from UI selector fields.
	 *
	 * @param bean
	 *        the schedule bean being saved
	 * @throws Exception
	 *         if expression generation fails
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void preSave(JobScheduleExtension bean) throws Exception {
		UserProxyExtension runAs = bean.getRunAs();
		if ((! Boolean.TRUE.equals(bean.getDisabled())) && (runAs != null) && userService.isUserInactive(runAs.getBizId())) {
			throw new ValidationException(JobSchedule.runAsPropertyName,
					"This job cannot run as an inactive user. Choose another user to run it as, or disable the job.");
		}

		StringBuilder expression = new StringBuilder(128);

		// append seconds
		expression.append("0 ");

		// append minutes
		if (ALL_CODE.equals(bean.getAllMinutes())) {
			expression.append(ALL_CODE);
		} else {
			for (int i = 0, l = 60; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, MINUTE_PREFIX + i))) {
					expression.append(i).append(',');
				}
			}
			expression.setLength(expression.length() - 1); // remove last comma
		}
		expression.append(' ');

		// append hours
		if (ALL_CODE.equals(bean.getAllHours())) {
			expression.append(ALL_CODE);
		} else {
			for (int i = 0, l = 24; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, HOUR_PREFIX + i))) {
					expression.append(i).append(',');
				}
			}
			expression.setLength(expression.length() - 1); // remove last comma
		}
		expression.append(' ');

		// append days
		String allDays = bean.getAllDays();
		String allWeekdays = bean.getAllWeekdays();
		if (ALL_CODE.equals(allDays)) {
			if (SELECTED_CODE.equals(allWeekdays)) {
				expression.append(ANY_CODE);
			} else {
				expression.append(ALL_CODE);
			}
		} else if (LAST_DAY_CODE.equals(allDays)) {
			expression.append(LAST_DAY_CODE);
		} else if (LAST_WEEK_DAY_CODE.equals(allDays)) {
			expression.append(LAST_WEEK_DAY_CODE);
		} else {
			for (int i = 1, l = 32; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, DAY_PREFIX + i))) {
					expression.append(i).append(',');
				}
			}
			expression.setLength(expression.length() - 1); // remove last comma
		}
		expression.append(' ');

		// append months
		if (ALL_CODE.equals(bean.getAllMonths())) {
			expression.append(ALL_CODE);
		} else {
			for (int i = 1, l = 13; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, MONTH_PREFIX + i))) {
					expression.append(i).append(',');
				}
			}
			expression.setLength(expression.length() - 1); // remove last comma
		}
		expression.append(' ');

		// append weekdays
		if (ALL_CODE.equals(bean.getAllWeekdays())) {
			expression.append(ANY_CODE);
		} else {
			for (int i = 1, l = 8; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, WEEKDAY_PREFIX + i))) {
					expression.append(i).append(',');
				}
			}
			expression.setLength(expression.length() - 1); // remove last comma
		}

		bean.setCronExpression(expression.toString());
	}

	/**
	 * Reschedule this job after any runAs user name change has been flushed.
	 *
	 * @param bean
	 *        the saved schedule bean
	 * @throws Exception
	 *         if unschedule/schedule operations fail
	 */
	@Override
	public void postSave(JobScheduleExtension bean) throws Exception {
		// Re-schedule the job
		final JobScheduler jobScheduler = EXT.getJobScheduler();
		jobScheduler.unscheduleJob(bean.getBizId(), CORE.getCustomer().getName());
		if (! Boolean.TRUE.equals(bean.getDisabled())) {
			jobScheduler.scheduleJob(bean.toJobSchedule(), bean.getRunAs().toMetaDataUser());
		}
	}

	/**
	 * Unschedules the persisted job before deleting the schedule record.
	 *
	 * @param bean
	 *        the schedule being deleted
	 * @throws Exception
	 *         if unscheduling fails
	 */
	@Override
	public void preDelete(JobScheduleExtension bean) throws Exception {
		EXT.getJobScheduler().unscheduleJob(bean.getBizId(), CORE.getCustomer().getName());
	}

	/**
	 * Validates selector combinations and minimum field selections, and that an enabled schedule's end time
	 * is not before its start time, which would stop the job scheduler starting.
	 *
	 * @param bean
	 *        the schedule bean under validation
	 * @param e
	 *        the validation exception collector
	 * @throws Exception
	 *         if validation processing fails
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void validate(JobScheduleExtension bean, ValidationException e)
			throws Exception {
		if ((!ALL_CODE.equals(bean.getAllDays())) && (!ALL_CODE.equals(bean.getAllWeekdays()))) {
			e.getMessages()
					.add(new Message(new String[] { JobSchedule.allDaysPropertyName, JobSchedule.allWeekdaysPropertyName },
							"Choose week days or days of the month, but not both"));
		}

		if (SELECTED_CODE.equals(bean.getAllMinutes())) {
			boolean found = false;
			for (int i = 0, l = 60; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, MINUTE_PREFIX + i))) {
					found = true;
					break;
				}
			}
			if (!found) {
				e.getMessages().add(new Message(JobSchedule.allMinutesPropertyName, "Must select at least one minute."));
			}
		}
		if (SELECTED_CODE.equals(bean.getAllHours())) {
			boolean found = false;
			for (int i = 0, l = 24; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, HOUR_PREFIX + i))) {
					found = true;
					break;
				}
			}
			if (!found) {
				e.getMessages().add(new Message(JobSchedule.allHoursPropertyName, "Must select at least one hour."));
			}
		}
		if (SELECTED_CODE.equals(bean.getAllDays())) {
			boolean found = false;
			for (int i = 1, l = 32; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, DAY_PREFIX + i))) {
					found = true;
					break;
				}
			}
			if (!found) {
				e.getMessages().add(new Message(JobSchedule.allDaysPropertyName, "Must select at least one day."));
			}
		}
		if (SELECTED_CODE.equals(bean.getAllMonths())) {
			boolean found = false;
			for (int i = 1, l = 13; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, MONTH_PREFIX + i))) {
					found = true;
					break;
				}
			}
			if (!found) {
				e.getMessages().add(new Message(JobSchedule.allMonthsPropertyName, "Must select at least one month."));
			}
		}
		if (SELECTED_CODE.equals(bean.getAllWeekdays())) {
			boolean found = false;
			for (int i = 1, l = 8; i < l; i++) {
				if (Boolean.TRUE.equals(Binder.get(bean, WEEKDAY_PREFIX + i))) {
					found = true;
					break;
				}
			}
			if (!found) {
				e.getMessages().add(new Message(JobSchedule.allWeekdaysPropertyName, "Must select at least one week day."));
			}
		}

		if (! Boolean.TRUE.equals(bean.getDisabled())) {
			DateTime startTime = bean.getStartTime();
			DateTime endTime = bean.getEndTime();
			if ((startTime != null) && (endTime != null) && endTime.before(startTime)) {
				e.getMessages().add(new Message(JobSchedule.endTimePropertyName, "The end time cannot be before the start time."));
			}
		}
	}
}
