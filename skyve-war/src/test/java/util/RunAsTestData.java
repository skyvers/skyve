package util;

import java.util.Objects;

import org.skyve.CORE;
import org.skyve.metadata.model.Persistent;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.JobSchedule.JobScheduleExtension;
import modules.admin.ReportTemplate.ReportTemplateExtension;
import modules.admin.User.UserExtension;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminJob;
import modules.admin.domain.JobSchedule;
import modules.admin.domain.UserRole;

/**
 * Builds the users, job schedules and report templates that tests of the run as user checks need,
 * and changes their rows directly where a bizlet would refuse the change.
 */
public final class RunAsTestData {
	private RunAsTestData() {
		// static helpers only
	}

	/**
	 * Saves an active user with the basic user role, so that they can be a schedule's run as user.
	 *
	 * @return The saved user.
	 */
	public static UserExtension saveUser() {
		return saveUser("admin.BasicUser");
	}

	/**
	 * Saves an active user with one role and no groups.
	 *
	 * @param roleName The module qualified role name.
	 * @return The saved user.
	 */
	public static UserExtension saveUser(String roleName) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName("runas." + System.nanoTime());
		user.setInactive(Boolean.FALSE);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		user.addRolesElement(role);
		return CORE.getPersistence().save(user);
	}

	/**
	 * Saves an inactive user with the basic user role.
	 *
	 * @return The saved user.
	 */
	public static UserExtension saveInactiveUser() {
		UserExtension user = saveUser();
		user.setInactive(Boolean.TRUE);
		return CORE.getPersistence().save(user);
	}

	/**
	 * Retrieves the user proxy that a schedule's run as attribute refers to.
	 *
	 * @param user A saved user.
	 * @return The user's proxy.
	 */
	public static UserProxyExtension proxy(UserExtension user) {
		return CORE.getPersistence().retrieve(AdminDocument.USER_PROXY, user.getBizId());
	}

	/**
	 * Builds a job schedule that runs the backup job every minute.
	 *
	 * @param runAs The user to run the job as.
	 * @param disabled Whether the schedule is disabled; null counts as enabled.
	 * @return The unsaved schedule.
	 */
	public static JobScheduleExtension job(UserProxyExtension runAs, Boolean disabled) {
		JobScheduleExtension result = JobSchedule.newInstance();
		result.setJobName(AdminJob.J_BACKUP.scheduledJobName());
		result.setRunAs(runAs);
		result.setDisabled(disabled);
		return result;
	}

	/**
	 * Builds a uniquely named report template without parameters that, when scheduled, runs every hour and is emailed to its run as user.
	 *
	 * @param runAs The user to run the report as.
	 * @param scheduled Whether the report is scheduled.
	 * @return The unsaved report template.
	 */
	public static ReportTemplateExtension report(UserProxyExtension runAs, boolean scheduled) {
		ReportTemplateExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.REPORT_TEMPLATE);
		// unique, as some tests commit their reports
		result.setName("runas.report." + System.nanoTime());
		result.getParameters().clear();
		result.setAllHours("*");
		result.setAllDays("*");
		result.setAllMonths("*");
		result.setAllWeekdays("*");
		result.setRunAs(runAs);
		result.getUsersToEmail().clear();
		result.addUsersToEmailElement(runAs);
		result.setScheduled(Boolean.valueOf(scheduled));
		return result;
	}

	/**
	 * Sets a boolean column of an admin document's row, bypassing its bizlet.
	 * Evict any loaded bean for the row before reading it again.
	 *
	 * @param document The admin document.
	 * @param column The column name.
	 * @param value The new value, or null.
	 * @param bizId The row's bizId.
	 */
	public static void setColumn(AdminDocument document, String column, Boolean value, String bizId) {
		CORE.getPersistence().newSQL("update " + table(document) + " set " + column + " = :value where bizId = :bizId")
				.putParameter("value", value)
				.putParameter("bizId", bizId, false)
				.execute();
	}

	/**
	 * Sets a text column of an admin document's row, bypassing its bizlet.
	 * Evict any loaded bean for the row before reading it again.
	 *
	 * @param document The admin document.
	 * @param column The column name.
	 * @param value The new value, or null.
	 * @param bizId The row's bizId.
	 */
	public static void setColumn(AdminDocument document, String column, String value, String bizId) {
		CORE.getPersistence().newSQL("update " + table(document) + " set " + column + " = :value where bizId = :bizId")
				.putParameter("value", value, false)
				.putParameter("bizId", bizId, false)
				.execute();
	}

	/**
	 * The table an admin document is persisted in.
	 *
	 * @param document The admin document.
	 * @return The document's persistent identifier.
	 */
	private static String table(AdminDocument document) {
		Persistent persistent = Objects.requireNonNull(document.toDocument().getPersistent());
		return Objects.requireNonNull(persistent.getPersistentIdentifier());
	}
}
