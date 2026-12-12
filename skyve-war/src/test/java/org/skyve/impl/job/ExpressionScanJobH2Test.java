package org.skyve.impl.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import org.hibernate.Session;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.backup.Truncate;
import org.skyve.impl.bind.ExpressionSelfTest;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.report.freemarker.FreemarkerReportUtil;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.JobStatus;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELContext;
import jakarta.el.ELException;
import jakarta.el.ELManager;
import jakarta.el.ExpressionFactory;
import jakarta.el.MethodExpression;
import jakarta.el.ValueExpression;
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
 * asked. The log's limits are tested too: an excerpt of each part once, its characters escaped, and a cap on the
 * refusals listed.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class ExpressionScanJobH2Test extends AbstractH2TestTruncate {
	/** The text the fake gate refuses. */
	private static final String REFUSED = "refused";
	/** The text that makes the fake gate give no replacement. */
	private static final String NO_FIX = "noFix";
	/** The fake gate's replacement of {@value #REFUSED}. */
	private static final String REPLACEMENT = "accepted";
	/** The text that makes the fake gate give more problems than the log lists. */
	private static final String MANY = "many";
	/** How many problems the fake gate gives for {@value #MANY}. */
	private static final int MANY_PROBLEMS = ExpressionScanJob.MAX_LISTED_REFUSALS + 5;
	/** The line of the fake gate's problem with {@value #REFUSED} after {@code bean.}, with a replacement. */
	private static final String PROBLEM = "  at line 1, column 6 of the expression (decimalOperator): Not refused Replace \"refused\" with \"accepted\".";
	/** The line of the fake gate's problem with {@value #REFUSED} after {@code bean.}, with no replacement. */
	private static final String PROBLEM_WITHOUT_FIX = "  at line 1, column 6 of the expression (decimalOperator): Not refused";
	/** Numbers the names of the rows the tests save, which must be unique. */
	private static final AtomicInteger NAMES = new AtomicInteger();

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
			int count = text.contains(MANY) ? MANY_PROBLEMS : 1;
			List<GateProblem> problems = new ArrayList<>(count);
			for (int i = 0; i < count; i++) {
				problems.add(new GateProblem(offset, REFUSED.length(), 1, offset + 1, GateRules.DECIMAL_OPERATOR, REFUSED, REPLACEMENT, replacement, "Not " + REFUSED));
			}
			return GateResult.refuse(problems);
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

	/**
	 * Starts FreeMarker for the stored templates, then empties the tables before the class's first test, as the base
	 * class empties them after each test. Every class in a JVM shares the H2 database, and a class that ran earlier may
	 * have committed rows, such as a configuration, which the scan would count, as it reads every row of the customer.
	 *
	 * @throws Exception if the tables cannot be emptied
	 */
	@BeforeAll
	static void initFreemarkerAndEmptyTheTablesOfEarlierClasses() throws Exception {
		FreemarkerReportUtil.init();
		internalBefore();
		internalAfter(false);
		Persistence persistence = CORE.getPersistence();
		persistence.begin();
		try {
			Truncate.truncate("PUBLIC", true, true);
		}
		finally {
			persistence.commit(true);
		}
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
		ReportTemplate template = template("<p>${bean.name}</p><@format expression=\"{el:bean.refused}\" /><@format bean=bean expression='Hi {el:bean.clean}'/><@format expression=\"{el:bean.refused.noFix}\"/>");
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
					() -> assertTrue(listed(log, "admin.Communication " + communication.getBizId() + " subject: {el:bean.refused}", PROBLEM), joined),
					() -> assertFalse(joined.contains("{bean.refused}"), "a part that is not el or rtel is not checked"),
					() -> assertFalse(gate.contexts.containsKey("refused.key"), "a part that is not el or rtel is not checked"),
					() -> assertTrue(listed(log, "admin.Configuration " + configuration.getBizId() + " passwordResetEmailSubject: {rtel:bean.refused}", PROBLEM), joined),
					() -> assertTrue(listed(log, "admin.ReportTemplate " + template.getBizId() + " template: {el:bean.refused}", PROBLEM), joined),
					() -> assertTrue(listed(log, "admin.ReportTemplate " + template.getBizId() + " template: {el:bean.refused.noFix}", PROBLEM_WITHOUT_FIX), joined),
					() -> assertTrue(listed(log, "admin.ImportExportColumn " + column.getBizId() + " bindingExpression: {el:bean.refused}", PROBLEM), joined),
					() -> assertTrue(listed(log, "admin.Tag " + tag.getBizId() + " documentCondition: {el:bean.refused}", PROBLEM), joined),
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
		assertAll(() -> assertTrue(listed(log, "admin.Communication " + escaped.getBizId() + " subject: {el:bean.refused|Integer}", PROBLEM), joined),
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
	void aRowWithAnEmptyDocumentNameIsCheckedUntyped() {
		Communication communication = communication("{el:bean.refused.empty}", null);
		stored("ADM_Communication", "documentName", communication, "");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertFalse(joined.contains("cannot be found"), "an empty name names no document, as the evaluator reads it"),
					() -> assertNull(gate.contexts.get("bean.refused.empty").document(), "its expressions are checked untyped"),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void aFailedSelfTestIsInBothLogsWhateverTheScanFinds() {
		communication("{el:bean.clean}", null);
		List<String> log = new ArrayList<>();
		String server;
		String failure;
		try {
			failure = Objects.requireNonNull(ExpressionSelfTest.run(new RefusingFactory()));
			server = ExpressionScanJob.scan(new FakeGate(), CORE.getPersistence(), log);
		}
		finally {
			ExpressionSelfTest.run(ELManager.getExpressionFactory());
		}

		String line = "Whatever this scan finds, every expression from data is refused when it runs, as the EL implementation failed Skyve's expression self-test at startup: " + failure;
		assertAll(() -> assertEquals(line, log.get(log.size() - 1)),
					() -> assertTrue(server.contains(": nothing refused. "), server),
					() -> assertTrue(server.endsWith("\n" + line), server));
	}

	@Test
	@SuppressWarnings("resource") // forEachRow closes the rows the mocked queries give
	void rowsThatCannotBeClosedFailLoudlyAndAFailureWhileReadingIsRethrown() {
		IllegalStateException reading = new IllegalStateException("reading");
		Exception closing = new Exception("closing");
		DocumentQuery unclosable = mock(DocumentQuery.class);
		when(unclosable.projectedIterable()).thenReturn(rows(List.of(), closing));
		DocumentQuery unreadable = mock(DocumentQuery.class);
		when(unreadable.projectedIterable()).thenReturn(rows(List.of(mock(Bean.class)), null));

		IllegalStateException wrapped = assertThrows(IllegalStateException.class, () -> ExpressionScanJob.forEachRow(unclosable, row -> { /* none */ }));
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> ExpressionScanJob.forEachRow(unreadable, row -> { throw reading; }));

		assertAll(() -> assertEquals("Could not close the rows of the expression scan", wrapped.getMessage()),
					() -> assertSame(closing, wrapped.getCause()),
					() -> assertSame(reading, thrown, "a runtime failure is rethrown as it is"));
	}

	@Test
	void theNamesTheScanQueriesAreTheAdminModules() {
		assertAll(() -> assertEquals(ImportExportColumn.DOCUMENT_NAME, AppConstants.IMPORT_EXPORT_COLUMN_DOCUMENT_NAME),
					() -> assertEquals(Tag.actionModuleNamePropertyName, AppConstants.ACTION_MODULE_NAME_ATTRIBUTE_NAME),
					() -> assertEquals(Tag.actionDocumentNamePropertyName, AppConstants.ACTION_DOCUMENT_NAME_ATTRIBUTE_NAME));
	}

	@Test
	void executeScansWithTheGateAndMarksTheRelease() {
		Communication refused = communication("{el:bean.contactType == 'Person'}", "Dear {el:bean.name}");
		Communication clean = communication("{el:bean.contactType == 'person'}", "Dear {el:bean.name}");
		ExpressionScanJob job = new ExpressionScanJob();
		job.setDisplayName("Scan");

		job.execute();

		List<String> log = job.getLog();
		String joined = String.join("\n", log);
		String part = "admin.Communication " + refused.getBizId() + " subject: {el:bean.contactType == 'Person'}";
		int index = log.indexOf(part);
		assertAll(() -> assertEquals("Scan" + ExpressionScanJob.RELEASE_SUFFIX, job.getDisplayName()),
					() -> assertEquals("Expression scan for Skyve " + UtilImpl.SKYVE_VERSION, log.get(0)),
					() -> assertTrue(index > 0, joined),
					() -> assertTrue(log.get(index + 1).startsWith("  at line 1, column 21 of the expression (" + GateRules.ENUM_STRING + "): "), joined),
					() -> assertTrue(log.get(index + 1).endsWith(" Replace \"'Person'\" with \"'person'\"."), joined),
					() -> assertFalse(joined.contains(clean.getBizId()), "the gate accepts the clean row: " + joined),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1), "the gate refuses one row"));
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

	@Test
	void aRefusedPartIsEchoedOnceAsAnExcerptAroundItsFirstProblem() {
		String padding = "a + ".repeat(100);
		Communication longPart = communication("{el:bean.refused\n" + "admin.Communication forged}", "{el:" + padding + "bean.refused.long + " + padding + "}");
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String prefix = "admin.Communication " + longPart.getBizId() + " body: ";
		String excerpt = log.stream().filter(line -> line.startsWith(prefix)).findFirst().orElse("").substring(prefix.length());
		String subject = "admin.Communication " + longPart.getBizId() + " subject: {el:bean.refused<U+000A>admin.Communication forged}";
		assertAll(() -> assertEquals(1, log.stream().filter(line -> line.startsWith(prefix)).count(), "the part is echoed once, not once per problem"),
					() -> assertEquals(ExpressionScanJob.EXCERPT_LENGTH + 2, excerpt.length(), excerpt),
					() -> assertTrue(excerpt.startsWith("\u2026") && excerpt.endsWith("\u2026"), excerpt),
					() -> assertTrue(excerpt.contains("bean.refused.long"), "the excerpt is around the problem: " + excerpt),
					() -> assertTrue(listed(log, subject, PROBLEM), "a line character is written out: " + log),
					() -> assertTrue(log.stream().noneMatch(line -> line.contains("\n")), "no stored text starts a line"));
	}

	@Test
	void refusalsPastTheLimitAreCountedNotListed() {
		Communication communication = communication("{el:bean.refused.many}", null);
		FakeGate gate = new FakeGate();
		List<String> log = new ArrayList<>();

		String server = ExpressionScanJob.scan(gate, CORE.getPersistence(), log);

		String firstLines = server.substring(server.indexOf("Its first lines:\n") + "Its first lines:\n".length());
		assertAll(() -> assertEquals(1 + 1 + ExpressionScanJob.MAX_LISTED_REFUSALS + 3, log.size(), "the release, the part, the listed refusals and the totals"),
					() -> assertEquals("admin.Communication " + communication.getBizId() + " subject: {el:bean.refused.many}", log.get(1)),
					() -> assertEquals("and 5 more refusal(s), not listed", log.get(log.size() - 3)),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1)),
					() -> assertTrue(server.startsWith("Expression scan of customer " + CORE.getCustomer().getName() + " for Skyve " + UtilImpl.SKYVE_VERSION +
														": 1 row(s) refused, with " + MANY_PROBLEMS + " refusal(s). Scanned 1 communication(s)"), server),
					() -> assertTrue(server.contains("Admin, Jobs, which the JobMaintainer role reads"), server),
					() -> assertEquals(log.subList(1, 1 + ExpressionScanJob.MAX_SERVER_LOG_LINES), List.of(firstLines.split("\n")), "the log's first lines"));
	}

	@Test
	void theServerLogHasTheTotalsWhenNothingIsRefused() {
		communication("{el:bean.clean}", null);

		String server = ExpressionScanJob.scan(new FakeGate(), CORE.getPersistence(), new ArrayList<>());

		assertEquals("Expression scan of customer " + CORE.getCustomer().getName() + " for Skyve " + UtilImpl.SKYVE_VERSION +
						": nothing refused. Scanned 1 communication(s), 0 configuration(s), 0 report template(s), 0 import/export column(s) and 0 tag(s).", server);
	}

	@Test
	void shownTextIsCutWithoutSplittingAPair() {
		String pair = "\uD83D\uDE00";
		String text = "x".repeat(ExpressionScanJob.EXCERPT_LENGTH) + pair + "y".repeat(ExpressionScanJob.EXCERPT_LENGTH);
		String startsInAPair = "z".repeat(ExpressionScanJob.EXCERPT_LENGTH + 100) + pair + "y".repeat(ExpressionScanJob.EXCERPT_LENGTH - 1);

		String cutBeforeThePair = ExpressionScanJob.shown("ab" + pair, 3);
		// the window would end between the pair's two halves
		String endsBeforeThePair = ExpressionScanJob.excerpt(text, (ExpressionScanJob.EXCERPT_LENGTH / 2) + 1);
		// the window would start between the pair's two halves
		String startsAfterThePair = ExpressionScanJob.excerpt(startsInAPair, startsInAPair.length());

		assertAll(() -> assertEquals("ab\u2026", cutBeforeThePair),
					() -> assertEquals('\u2026' + "x".repeat(ExpressionScanJob.EXCERPT_LENGTH - 1) + '\u2026', endsBeforeThePair),
					() -> assertEquals('\u2026' + "y".repeat(ExpressionScanJob.EXCERPT_LENGTH - 1), startsAfterThePair),
					() -> assertEquals("a<U+0009>b<U+200E>", ExpressionScanJob.shown("a\tb\u200E", 10)));
	}

	@Test
	void formatExpressionsReadsTheDirectivesParametersAsFreeMarkerParsesThem() {
		assertAll(() -> assertEquals(List.of("one"), formats("<@format bean=x pattern=\"a>b\" expression=\"one\"/>")),
					() -> assertEquals(List.of(), formats("[@format expression='two'/]"), "square brackets are text to the stored configuration"),
					() -> assertEquals(List.of("th\\\"ree"), formats("<@format expression = \"th\\\"ree\" />")),
					() -> assertEquals(List.of("raw"), formats("<@format expression=r\"raw\"/>")),
					() -> assertEquals(List.of("a", "b"), formats("<@format expression='a'/> text <@format expression=\"b\"></@format>")),
					() -> assertEquals(List.of(), formats("<@formatter expression=\"no\"/>")),
					() -> assertEquals(List.of(), formats("<@format myexpression=\"no\" expressions=\"no\"/>")),
					() -> assertEquals(List.of(), formats("<@format x=1/> expression=\"after the directive\"")),
					() -> assertEquals(List.of(), formats("@format expression=\"no bracket\"")),
					() -> assertEquals(List.of(), formats("<@format expression=bean.unquoted/>")),
					() -> assertEquals(List.of(), formats("<#-- <@format expression=\"commented\"/> -->")),
					() -> assertEquals(List.of(), formats("<#noparse><@format expression=\"not parsed\"/></#noparse>")),
					() -> assertEquals(List.of(), formats("<@format expression=\"unclosed")));
	}

	@Test
	void aTemplateThatDoesNotParseIsRefusedThoughItsFormatsCannotBeRead() {
		ReportTemplate template = template("<@format expression=\"{el:bean.refused.unparsed}\"");
		List<String> log = new ArrayList<>();

		ExpressionScanJob.scan(new FakeGate(), CORE.getPersistence(), log);

		String joined = String.join("\n", log);
		assertAll(() -> assertTrue(log.stream().anyMatch(line -> line.startsWith("admin.ReportTemplate " + template.getBizId() + " template: ") && line.contains("does not parse")), joined),
					() -> assertFalse(joined.contains("bean.refused.unparsed"), joined),
					() -> assertEquals("1 row(s) refused", log.get(log.size() - 1)));
	}

	@Test
	void aUserWhoReadsOnlyTheirOwnRowsScansEveryRowOfTheCustomer() {
		communication("{el:bean.clean}", null);
		tag("{el:bean.clean}");
		String customerName = CORE.getCustomer().getName();
		User narrow = ownRowsOnly(customerName);
		List<String> unscoped = new ArrayList<>();
		ExpressionScanJob job = new ExpressionScanJob();
		try {
			newSession(narrow);
			ExpressionScanJob.scan(ExpressionGate.get(), CORE.getPersistence(), unscoped);
			job.execute();
		}
		finally {
			newSession(superUser(customerName));
		}

		List<String> log = job.getLog();
		assertAll(() -> assertEquals("Scanned 0 communication(s), 0 configuration(s), 0 report template(s), 0 import/export column(s) and 0 tag(s)",
										unscoped.get(unscoped.size() - 2),
										"the user reads none of the rows another user saved"),
					() -> assertEquals("Scanned 1 communication(s), 0 configuration(s), 0 report template(s), 0 import/export column(s) and 1 tag(s)",
										log.get(log.size() - 2),
										"the job reads every row of the customer"));
	}

	/**
	 * Begins the thread's persistence again as a super user of a customer, after the startup check ended it.
	 */
	private static void resume(String customerName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(superUser(customerName));
		persistence.begin();
	}

	/**
	 * Makes the tests' super user of a customer.
	 */
	private static SuperUser superUser(String customerName) {
		SuperUser result = new SuperUser();
		result.setCustomerName(customerName);
		result.setName("TestUser");
		result.setId("TestUser");
		return result;
	}

	/**
	 * Makes a user of a customer who reads only the rows they saved, of every document.
	 */
	private static User ownRowsOnly(String customerName) {
		UserImpl result = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				return DocumentPermissionScope.user;
			}
		};
		result.setCustomerName(customerName);
		result.setName("ownRowsOnly");
		result.setId("ownRowsOnly");
		return result;
	}

	/**
	 * Sets the user on the thread's persistence with no document filter left on it, as a new persistence has, so that
	 * the user's own scopes apply.
	 */
	@SuppressWarnings("resource") // the persistence owns the session
	private static void newSession(User user) {
		Session session = ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession();
		for (Object name : session.getSessionFactory().getDefinedFilterNames()) {
			session.disableFilter((String) name);
		}
		AbstractPersistence.get().setUser(user);
	}

	/**
	 * Tells whether a part is listed with a problem on the next line.
	 */
	private static boolean listed(List<String> log, String part, String problem) {
		int index = log.indexOf(part);
		return (index >= 0) && (index + 1 < log.size()) && problem.equals(log.get(index + 1));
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
		result.setDescription(uniqueName());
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
	 * Returns the expressions of a stored template's format directives, as the scan reads them.
	 *
	 * @param template the template's markup
	 * @return the expressions
	 */
	private static List<String> formats(String template) {
		return FreemarkerReportUtil.formatExpressions("scanned.ftlh", template);
	}

	/**
	 * Returns rows that iterate the given beans and, when closed, throw the given exception.
	 *
	 * @param beans the rows
	 * @param onClose what closing throws, or {@code null} for nothing
	 * @return the rows
	 */
	@SuppressWarnings("resource") // the caller, forEachRow, closes them
	private static AutoClosingIterable<Bean> rows(List<Bean> beans, @Nullable Exception onClose) {
		return new AutoClosingIterable<>() {
			@Override
			public Iterator<Bean> iterator() {
				return beans.iterator();
			}

			@Override
			public void close() throws Exception {
				if (onClose != null) {
					throw onClose;
				}
			}
		};
	}

	/**
	 * An EL implementation that parses nothing, so that it fails Skyve's expression self-test, and is Expressly
	 * otherwise.
	 */
	private static final class RefusingFactory extends ExpressionFactory {
		private final ExpressionFactory expressly = ELManager.getExpressionFactory();

		@Override
		public ValueExpression createValueExpression(ELContext context, String expression, Class<?> expectedType) {
			throw new ELException("Encountered nothing it parses");
		}

		@Override
		public ValueExpression createValueExpression(Object instance, Class<?> expectedType) {
			return expressly.createValueExpression(instance, expectedType);
		}

		@Override
		public MethodExpression createMethodExpression(ELContext context, String expression, Class<?> expectedReturnType, Class<?>[] expectedParamTypes) {
			return expressly.createMethodExpression(context, expression, expectedReturnType, expectedParamTypes);
		}

		@Override
		public <T> T coerceToType(Object obj, Class<T> targetType) {
			return expressly.coerceToType(obj, targetType);
		}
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
		result.setName(uniqueName());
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
		result.setName(uniqueName());
		result.setActionModuleName("admin");
		result.setActionDocumentName("Contact");
		result.setDocumentCondition(null);
		Tag saved = save(result);
		stored("ADM_Tag", "documentCondition", saved, condition);
		return saved;
	}

	/**
	 * Returns a name no other row of the test has, as the fixtures' random names may repeat.
	 */
	private static String uniqueName() {
		return "Expression scan " + NAMES.incrementAndGet();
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
