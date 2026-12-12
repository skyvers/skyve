package org.skyve.impl.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.report.freemarker.FreemarkerReportUtil;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.JobStatus;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Communication;
import modules.admin.domain.Configuration;
import modules.admin.domain.ImportExport;
import modules.admin.domain.ImportExportColumn;
import modules.admin.domain.Job;
import modules.admin.domain.ReportTemplate;
import modules.admin.domain.Tag;
import util.AbstractH2TestTruncate;

/**
 * Tests the expression scan ({@link ExpressionScanJob}) against rows stored in H2: each source's refused expressions
 * are listed with their row, field, place, message and replacement; clean rows write nothing; the parts are read as
 * formatting reads them; each source is typed as it is formatted; and the startup check runs the scan once per
 * release. A fake gate refuses every expression with {@value #REFUSED} in it, so that the test knows what the scan
 * asked.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class ExpressionScanJobH2Test extends AbstractH2TestTruncate {
	/** The text the fake gate refuses. */
	private static final String REFUSED = "refused";
	/** The text that makes the fake gate give no replacement. */
	private static final String NO_FIX = "noFix";
	/** The fake gate's replacement of {@value #REFUSED}. */
	private static final String REPLACEMENT = "accepted";

	/**
	 * A gate that refuses an expression containing {@value #REFUSED}, at that text, and records the contexts it was
	 * asked in, by expression.
	 */
	private static final class FakeGate implements ExpressionGate {
		/** The contexts, by expression. */
		final Map<String, GateContext> contexts = new LinkedHashMap<>();

		@Override
		public GateResult check(String text, GateContext context) {
			contexts.put(text, context);
			int offset = text.indexOf(REFUSED);
			if (offset < 0) {
				return GateResult.accept(GateType.UNTYPED);
			}
			String replacement = text.contains(NO_FIX) ? null : REPLACEMENT;
			return GateResult.refuse(List.of(new GateProblem(offset, REFUSED.length(), 1, offset + 1, GateRules.DECIMAL_OPERATOR,
																REFUSED, REPLACEMENT, replacement, "Not " + REFUSED)));
		}

		@Override
		public List<String> members(GateType receiver, GateContext context) {
			return List.of();
		}

		@Override
		public java.util.Set<String> functions() {
			return java.util.Set.of();
		}
	}

	/**
	 * A job scheduler that records the one-shot jobs it is asked to run, and can be made to fail.
	 */
	private static final class RecordingJobScheduler extends MockJobScheduler {
		/** The jobs run, as customer, job name and user name. */
		final List<String> runs = new ArrayList<>();
		/** The customer whose run fails, or {@code null}. */
		String failFor;
		/** Whether every run fails. */
		boolean failAll;

		@Override
		public void runOneShotJob(@Nonnull JobMetaData job, @Nullable Bean parameter, @Nonnull User user) {
			String customerName = user.getCustomerName();
			if (failAll || Objects.equals(customerName, failFor)) {
				throw new IllegalStateException("No scheduler for " + customerName);
			}
			runs.add(customerName + ' ' + job.getName() + ' ' + user.getName());
		}
	}

	@BeforeAll
	static void initFreemarker() {
		FreemarkerReportUtil.init();
	}

	@AfterEach
	void restoreTheScheduler() {
		JobSchedulerStaticSingleton.set(new MockJobScheduler());
	}

	@Test
	void eachSourceListsItsRefusedRowsAndNothingForCleanRows() {
		Communication communication = communication("Dear {el:bean.refused}", "{el:bean.clean} and {bean.refused} and {i18n:refused.key}");
		Communication clean = communication("Dear {el:bean.clean}", "Hello {bean.contact.name}");
		Configuration configuration = configuration("{rtel:bean.refused}");
		ReportTemplate template = template("<p>${bean.name}</p><@format expression=\"{el:bean.refused}\" /><@format bean=bean expression='Hi {el:bean.clean}'/>[@format expression=\"{el:bean.refused.noFix}\"/]");
		ReportTemplate cleanTemplate = template("<@format expression=\"{el:bean.clean}\"/>");
		ImportExportColumn column = column("{el:bean.refused}");
		ImportExportColumn cleanColumn = column("{el:bean.clean}");
		Tag tag = tag("not{el:bean.refused}");
		Tag cleanTag = tag("{el:bean.clean}");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertEquals("Expression scan for Skyve " + UtilImpl.SKYVE_VERSION, log.get(0)),
					() -> assertTrue(log.contains("admin.Communication " + communication.getBizId() + " subject: {el:bean.refused} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertFalse(joined.contains("{bean.refused}"), "a part that is not el or rtel is not checked"),
					() -> assertFalse(gate.contexts.containsKey("refused.key"), "a part that is not el or rtel is not checked"),
					() -> assertTrue(log.contains("admin.Configuration " + configuration.getBizId() + " passwordResetEmailSubject: {rtel:bean.refused} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertTrue(log.contains("admin.ReportTemplate " + template.getBizId() + " template: {el:bean.refused} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertTrue(log.contains("admin.ReportTemplate " + template.getBizId() + " template: {el:bean.refused.noFix} at line 1, column 6 (decimalOperator): Not refused"), joined),
					() -> assertTrue(log.contains("admin.ImportExportColumn " + column.getBizId() + " bindingExpression: {el:bean.refused} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertTrue(log.contains("admin.Tag " + tag.getBizId() + " documentCondition: {el:bean.refused} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertFalse(joined.contains(clean.getBizId()), joined),
					() -> assertFalse(joined.contains(cleanTemplate.getBizId()), joined),
					() -> assertFalse(joined.contains(cleanColumn.getBizId()), joined),
					() -> assertFalse(joined.contains(cleanTag.getBizId()), joined),
					() -> assertTrue(gate.contexts.containsKey("bean.clean"), "clean rows are checked too"),
					() -> assertEquals("Scanned 2 communication(s), 1 configuration(s), 2 report template(s), 2 import/export column(s) and 2 tag(s)", log.get(log.size() - 2)),
					() -> assertEquals("5 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void eachSourceIsTypedAsItIsFormatted() {
		communication("{el:bean.refused.communication}", null);
		Communication untyped = communication("{el:bean.refused.untyped}", null);
		stored("ADM_Communication", "moduleName", untyped, null);
		stored("ADM_Communication", "documentName", untyped, null);
		configuration("{el:bean.refused.configuration}");
		template("<@format expression=\"{el:bean.refused.template}\"/>");
		column("{el:bean.refused.column}");
		tag("{el:bean.refused.tag}");
		FakeGate gate = new FakeGate();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), new ArrayList<>());

		GateContext communication = gate.contexts.get("bean.refused.communication");
		GateContext configuration = gate.contexts.get("bean.refused.configuration");
		GateContext template = gate.contexts.get("bean.refused.template");
		GateContext column = gate.contexts.get("bean.refused.column");
		GateContext tag = gate.contexts.get("bean.refused.tag");
		assertAll(() -> assertEquals(GateContext.Mode.DATA, communication.mode()),
					() -> assertEquals("Contact", communication.document().getName(), "the communication's own document"),
					() -> assertNull(gate.contexts.get("bean.refused.untyped").document(), "a communication that names no document is untyped"),
					() -> assertEquals("User", configuration.document().getName(), "the user whose password is reset"),
					() -> assertNull(template.document(), "a stored template's beans are known only when it runs"),
					() -> assertEquals("Contact", column.document().getName(), "the import's document"),
					() -> assertEquals("Contact", tag.document().getName(), "the tag action's document"),
					() -> assertSame(GateType.BOOLEAN, tag.target(), "a condition"),
					() -> assertNull(column.target()));
	}

	@Test
	void partsAreReadAsFormattingReadsThem() {
		Communication escaped = communication("\\{el:bean.refused} {el:bean.clean|Integer} {el:bean.refused|Integer}", "{el:bean.clean} {el:bean.refused");
		Communication twice = communication("{el:bean.refused} {el:bean.refused}", "{el: bean.refused }");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertTrue(log.contains("admin.Communication " + escaped.getBizId() + " subject: {el:bean.refused|Integer} at line 1, column 6 (decimalOperator): Not refused Replace \"refused\" with \"accepted\"."), joined),
					() -> assertEquals(1, log.stream().filter(line -> line.startsWith("admin.Communication " + escaped.getBizId() + " subject")).count(), "an escaped brace starts no part: " + joined),
					() -> assertFalse(gate.contexts.containsKey("bean.clean|Integer"), "the format suffix is not part of the expression"),
					() -> assertFalse(gate.contexts.containsKey("bean.refused|Integer"), "the format suffix is not part of the expression"),
					() -> assertTrue(log.contains("admin.Communication " + escaped.getBizId() + " body: The '{' at position 17 has no closing '}'"), joined),
					() -> assertEquals(3, log.stream().filter(line -> line.startsWith("admin.Communication " + twice.getBizId())).count(), joined),
					() -> assertFalse(gate.contexts.containsKey(" bean.refused "), "the expression is trimmed"),
					() -> assertEquals("2 row(s) refused", log.get(log.size() - 1), "a row is counted once"));
	}

	@Test
	void aStoredTemplateCallingAMethodIsListed() {
		ReportTemplate template = template("<p>${bean.name}</p>\n${bean.save()}");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String prefix = "admin.ReportTemplate " + template.getBizId() + " template: " + template.getTemplateName() + " at line 2, column ";
		String joined = String.join("\n", log);
		assertAll(() -> assertTrue(log.stream().anyMatch(line -> line.startsWith(prefix) && line.contains("save")), joined),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void rowsWithNothingToCheckAreScannedAndNotListed() {
		ReportTemplate empty = template(null);
		ReportTemplate unnamed = template("<@format expression=\"{el:bean.refused.unnamed}\"/>");
		stored("ADM_ReportTemplate", "templateName", unnamed, null);
		Tag noCondition = tag(null);
		Tag named = tag("refusedCondition");
		Communication noDocument = communication("{el:bean.refused.noDocument}", null);
		stored("ADM_Communication", "documentName", noDocument, null);
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertEquals("Scanned 1 communication(s), 0 configuration(s), 2 report template(s), 0 import/export column(s) and 2 tag(s)", log.get(log.size() - 2)),
					() -> assertFalse(joined.contains(empty.getBizId()), joined),
					() -> assertTrue(joined.contains("admin.ReportTemplate " + unnamed.getBizId() + " template: {el:bean.refused.unnamed}"), "a template with no name is still checked: " + joined),
					() -> assertFalse(joined.contains(noCondition.getBizId()), joined),
					() -> assertFalse(joined.contains(named.getBizId()), "a condition name is not an expression: " + joined),
					() -> assertFalse(gate.contexts.containsKey("refusedCondition")),
					() -> assertNull(gate.contexts.get("bean.refused.noDocument").document(), "a communication with a module and no document is untyped"),
					() -> assertEquals("2 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void aRowNamingADocumentThatDoesNotExistIsListed() {
		Communication communication = communication("{el:bean.refused.missing}", null);
		stored("ADM_Communication", "documentName", communication, "NoSuchDocument");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertTrue(log.stream().anyMatch(line -> line.startsWith("admin.Communication " + communication.getBizId() + " scanDocumentName: It names document admin.NoSuchDocument, which cannot be found")), joined),
					() -> assertNull(gate.contexts.get("bean.refused.missing").document(), "its expressions are checked untyped"),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void executeScansWithTheGateAndMarksTheRelease() {
		communication("{el:bean.total}", null);
		ExpressionScanJob job = new ExpressionScanJob();
		job.setDisplayName("Scan");

		job.execute();

		List<String> log = job.getLog();
		assertAll(() -> assertEquals("Scan" + ExpressionScanJob.RELEASE_SUFFIX, job.getDisplayName()),
					() -> assertEquals("Expression scan for Skyve " + UtilImpl.SKYVE_VERSION, log.get(0)),
					() -> assertEquals("0 row(s) refused", log.get(log.size() - 1), "the seam's gate accepts everything"));
	}

	@Test
	void executeNamesAnUnnamedRunByItsJob() {
		ExpressionScanJob job = new ExpressionScanJob();

		job.execute();

		assertEquals(ExpressionScanJob.JOB_NAME + ExpressionScanJob.RELEASE_SUFFIX, job.getDisplayName());
	}

	@Test
	void aCompleteRunOfThisReleaseIsAScan() {
		Persistence persistence = CORE.getPersistence();
		boolean none = ExpressionScanJob.AfterUpgrade.scanned(persistence);
		job("Scan stored expressions (Skyve 1.0)", JobStatus.complete);
		job("Scan stored expressions" + ExpressionScanJob.RELEASE_SUFFIX, JobStatus.failed);
		boolean failedOrOld = ExpressionScanJob.AfterUpgrade.scanned(persistence);
		job("Scan stored expressions" + ExpressionScanJob.RELEASE_SUFFIX, JobStatus.complete);
		boolean scanned = ExpressionScanJob.AfterUpgrade.scanned(persistence);

		assertAll(() -> assertFalse(none),
					() -> assertFalse(failedOrOld, "a failed run, or a run of another release, is no scan"),
					() -> assertTrue(scanned));
	}

	@Test
	void startupScansEachCustomerNotScannedForThisRelease() throws Exception {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		JobSchedulerStaticSingleton.set(scheduler);
		String customerName = CORE.getCustomer().getName();
		job("Scan stored expressions" + ExpressionScanJob.RELEASE_SUFFIX, JobStatus.complete);
		CORE.getPersistence().commit(true);
		List<String> others = new ArrayList<>();
		for (String name : ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames()) {
			if (! name.equals(customerName)) {
				others.add(name + ' ' + ExpressionScanJob.JOB_NAME + ' ' + ExpressionScanJob.AfterUpgrade.USER_NAME);
			}
		}

		new ExpressionScanJob.AfterUpgrade().execute(null);

		resume(customerName);
		assertEquals(others, scheduler.runs, "the customer scanned for this release is not scanned again");
	}

	@Test
	void startupScansACustomerWithNoScan() throws Exception {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		JobSchedulerStaticSingleton.set(scheduler);
		String customerName = CORE.getCustomer().getName();
		CORE.getPersistence().commit(true);

		new ExpressionScanJob.AfterUpgrade().execute(null);

		resume(customerName);
		assertTrue(scheduler.runs.contains(customerName + ' ' + ExpressionScanJob.JOB_NAME + ' ' + ExpressionScanJob.AfterUpgrade.USER_NAME), scheduler.runs.toString());
	}

	@Test
	void startupFailsLoudlyNamingTheCustomer() {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		String customerName = CORE.getCustomer().getName();
		scheduler.failFor = customerName;
		JobSchedulerStaticSingleton.set(scheduler);
		CORE.getPersistence().commit(true);

		JobExecutionException e = assertThrows(JobExecutionException.class, () -> new ExpressionScanJob.AfterUpgrade().execute(null));

		resume(customerName);
		assertAll(() -> assertTrue(e.getMessage().contains(customerName + ": No scheduler for " + customerName), e.getMessage()),
					() -> assertTrue(e.getCause() instanceof IllegalStateException));
	}

	@Test
	void startupNamesEveryFailedCustomer() {
		RecordingJobScheduler scheduler = new RecordingJobScheduler();
		scheduler.failAll = true;
		JobSchedulerStaticSingleton.set(scheduler);
		String customerName = CORE.getCustomer().getName();
		int customers = ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames().size();
		CORE.getPersistence().commit(true);

		JobExecutionException e = assertThrows(JobExecutionException.class, () -> new ExpressionScanJob.AfterUpgrade().execute(null));

		resume(customerName);
		assertAll(() -> assertTrue(e.getMessage().startsWith("Could not start the expression scan of " + customers + " customer(s)"), e.getMessage()),
					() -> assertEquals(customers - 1, e.getCause().getSuppressed().length));
	}

	/**
	 * Begins the thread's persistence again as a super user of a customer, after the startup check ended it.
	 */
	private static void resume(String customerName) {
		SuperUser user = new SuperUser();
		user.setCustomerName(customerName);
		user.setName("TestUser");
		user.setId("TestUser");
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(user);
		persistence.begin();
	}

	/**
	 * Saves a job history row.
	 */
	private static Job job(String displayName, JobStatus status) {
		Job result = Job.newInstance();
		result.setDisplayName(displayName);
		result.setStatus(status.toString());
		result.setStartTime(new Timestamp());
		return save(result);
	}

	/**
	 * Saves a communication of {@code admin.Contact}, then gives it a subject and body as a row saved before the upgrade
	 * has them, and nothing else in its scanned fields.
	 */
	private static Communication communication(String subject, String body) {
		Communication result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.COMMUNICATION);
		result.setModuleName("admin");
		result.setDocumentName("Contact");
		result.setSendFrom(null);
		result.setSendTo("someone@example.test");
		result.setCcTo(null);
		result.setSubject("Hi");
		result.setBody("Hi");
		result.setCalendarTitleExpression(null);
		result.setCalendarDescriptionExpression(null);
		Communication saved = save(result);
		stored("ADM_Communication", "subject", saved, subject);
		stored("ADM_Communication", "body", saved, body);
		return saved;
	}

	/**
	 * Saves the configuration with a password reset subject, and no body.
	 */
	private static Configuration configuration(String subject) {
		Configuration result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		// the startup settings are not stored, and the fixture's do not validate
		result.setStartup(null);
		result.setPasswordResetEmailSubject("Reset");
		result.setPasswordResetEmailBody("Reset {el:bean.userName}");
		Configuration saved = save(result);
		stored("ADM_Configuration", "passwordResetEmailSubject", saved, subject);
		return saved;
	}

	/**
	 * Saves a stored report template, then gives it its text as a row saved before the upgrade has it.
	 */
	private static ReportTemplate template(String template) {
		ReportTemplate result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.REPORT_TEMPLATE);
		ReportTemplate saved = save(result);
		stored("ADM_ReportTemplate", "template", saved, template);
		return saved;
	}

	/**
	 * Saves an export of {@code admin.Contact} with one column, gives the column its expression as a row saved before the
	 * upgrade has it, and returns the column.
	 */
	private static ImportExportColumn column(String expression) {
		ImportExport export = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.IMPORT_EXPORT);
		export.setModuleName("admin");
		export.setDocumentName("Contact");
		export.getImportExportColumns().clear();
		ImportExportColumn column = ImportExportColumn.newInstance();
		column.setColumnName("Column");
		column.setBindingName("expression");
		export.addImportExportColumnsElement(column);
		ImportExportColumn saved = save(export).getImportExportColumns().get(0);
		stored("ADM_ImportExportColumn", "bindingExpression", saved, expression);
		return saved;
	}

	/**
	 * Saves a tag on {@code admin.Contact}, then gives it its condition as a row saved before the upgrade has it.
	 */
	private static Tag tag(String condition) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setActionModuleName("admin");
		result.setActionDocumentName("Contact");
		result.setDocumentCondition(null);
		Tag saved = save(result);
		stored("ADM_Tag", "documentCondition", saved, condition);
		return saved;
	}

	/**
	 * Sets a field of a saved row in SQL, as a row saved before the upgrade has it, which validation may refuse now.
	 */
	private static void stored(String table, String column, PersistentBean bean, String value) {
		CORE.getPersistence().newSQL("update " + table + " set " + column + " = :value where bizId = :bizId")
								.putParameter("value", value, false)
								.putParameter("bizId", bean.getBizId(), false)
								.execute();
	}

	/**
	 * Saves a bean and flushes it.
	 */
	private static <T extends PersistentBean> T save(T bean) {
		Persistence persistence = CORE.getPersistence();
		T result = persistence.save(bean);
		persistence.flush();
		return result;
	}
}
