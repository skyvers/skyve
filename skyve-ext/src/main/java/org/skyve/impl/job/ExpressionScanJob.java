package org.skyve.impl.job;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.report.freemarker.FreemarkerReportUtil;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.Job;
import org.skyve.job.JobStatus;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Lists the stored rows of the current customer whose expressions the expression gate refuses ({@link ExpressionGate},
 * in the data mode), in the job's log: for each refusal, the row's document and bizId, the field, the expression,
 * where in it the problem is, the gate's message and its replacement. A row with nothing refused writes nothing; the
 * log ends with the number of rows scanned of each document and the number refused.
 *
 * <p>It scans the texts that users and administrators save as data, the rows of safe-el's inventory:
 * <ul>
 * <li>a communication's sender, recipients, CC, subject, body, and calendar title and description
 * ({@code admin.Communication}), typed against the communication's document when it names one;</li>
 * <li>the password reset email's subject and body ({@code admin.Configuration}), typed against {@code admin.User};</li>
 * <li>the {@code expression} of each {@code <@format>} directive in a stored FreeMarker report template
 * ({@code admin.ReportTemplate}), untyped, as a template's beans are known only when it runs, and what
 * {@link FreemarkerReportUtil#refusedMembers} finds in the template without rendering it: a template that does not
 * parse, a method that cannot be allowed, {@code ?new} and {@code ?api};</li>
 * <li>an export column's expression ({@code admin.ImportExportColumn}), typed against its import's document;</li>
 * <li>a tag's condition ({@code admin.Tag}), typed as a condition against the tag action's document.</li>
 * </ul>
 * Only the {@code el} and {@code rtel} parts of a text are checked, as the gate is in front of EL; text with an
 * opening brace and no closing one is listed too, as formatting it fails.
 *
 * <p>Every row of the customer is read, whoever runs the job ({@link DocumentPermissionScope#customer}). Nothing is
 * changed. The run's display name ends with the Skyve release it scanned for, which is how {@link AfterUpgrade} knows
 * that a release has been scanned.
 *
 * <p>It runs from the Control Panel, from a job schedule, and once at startup after an upgrade ({@link AfterUpgrade}).
 */
public class ExpressionScanJob extends Job {
	/** The job's name in the admin module. */
	public static final String JOB_NAME = "jExpressionScan";

	/** The end of a run's display name: the Skyve release whose gate it scanned with. */
	static final String RELEASE_SUFFIX = " (Skyve " + UtilImpl.SKYVE_VERSION + ")";

	/** The communication fields that hold templates. */
	private static final List<String> COMMUNICATION_FIELDS = List.of("sendFrom",
																		"sendTo",
																		"ccTo",
																		"subject",
																		"body",
																		"calendarTitleExpression",
																		"calendarDescriptionExpression");
	/** The configuration fields that hold templates, formatted against the user whose password is reset. */
	private static final List<String> CONFIGURATION_FIELDS = List.of(AppConstants.PASSWORD_RESET_EMAIL_SUBJECT_ATTRIBUTE_NAME,
																		AppConstants.PASSWORD_RESET_EMAIL_BODY_ATTRIBUTE_NAME);
	/** The report template field that holds the FreeMarker text. */
	private static final String TEMPLATE = "template";
	/** The import export column field that holds an expression. */
	private static final String BINDING_EXPRESSION = "bindingExpression";
	/** The tag field that holds a condition. */
	private static final String DOCUMENT_CONDITION = "documentCondition";
	/** The projected alias of a module's name read through another document. */
	private static final String MODULE_ALIAS = "scanModuleName";
	/** The projected alias of a document's name read through another document. */
	private static final String DOCUMENT_ALIAS = "scanDocumentName";
	/**
	 * A {@code <@format>} directive's {@code expression} parameter in FreeMarker's angle or square bracket syntax, as a
	 * quoted string: group 2 is its text.
	 */
	private static final Pattern FORMAT_EXPRESSION = Pattern.compile("[<\\[]@format\\b[^>\\]]*?\\bexpression\\s*=\\s*([\"'])(.*?)\\1",
																		Pattern.DOTALL);

	/** Logs the startup check. */
	private static final Logger SCAN_LOGGER = SkyveLoggerFactory.getLogger(ExpressionScanJob.class);

	/**
	 * Scans the customer's stored expressions with the gate, writing the refusals and the totals to the log, and marks
	 * the run with the Skyve release.
	 */
	@Override
	public void execute() {
		String displayName = getDisplayName();
		setDisplayName(((displayName == null) ? JOB_NAME : displayName) + RELEASE_SUFFIX);
		List<String> log = getLog();
		Consumer<Persistence> work = p -> scan(ExpressionGate.get(), p, log);
		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, work);
	}

	/**
	 * Scans the stored expressions of the persistence user's customer with a gate.
	 *
	 * @param gate the gate
	 * @param persistence the persistence, reading every row of the customer
	 * @param log the log to write the release, the refusals and the totals to
	 */
	static void scan(@Nonnull ExpressionGate gate, @Nonnull Persistence persistence, @Nonnull List<String> log) {
		log.add("Expression scan for Skyve " + UtilImpl.SKYVE_VERSION);
		Customer customer = persistence.getUser().getCustomer();
		Scan scan = new Scan(gate, customer, log);
		int communications = scanCommunications(scan, persistence);
		int configurations = scanConfigurations(scan, persistence);
		int templates = scanReportTemplates(scan, persistence);
		int columns = scanImportExportColumns(scan, persistence);
		int tags = scanTags(scan, persistence);
		log.add("Scanned " + communications + " communication(s), " + configurations + " configuration(s), " +
					templates + " report template(s), " + columns + " import/export column(s) and " + tags + " tag(s)");
		log.add(scan.refusedRows + " row(s) refused");
	}

	/**
	 * Scans the communications, typed against the document each names.
	 *
	 * @param scan the scan
	 * @param persistence the persistence
	 * @return the number of rows scanned
	 */
	private static int scanCommunications(@Nonnull Scan scan, @Nonnull Persistence persistence) {
		DocumentQuery query = query(persistence, AppConstants.COMMUNICATION_DOCUMENT_NAME, COMMUNICATION_FIELDS);
		query.addBoundProjection(AppConstants.MODULE_NAME_ATTRIBUTE_NAME, MODULE_ALIAS);
		query.addBoundProjection(AppConstants.DOCUMENT_NAME_ATTRIBUTE_NAME, DOCUMENT_ALIAS);
		int result = 0;
		for (Bean row : query.projectedResults()) {
			Row scanned = scan.row(AppConstants.COMMUNICATION_DOCUMENT_NAME, row);
			Document document = scanned.document(MODULE_ALIAS, DOCUMENT_ALIAS);
			for (String field : COMMUNICATION_FIELDS) {
				scanned.message(field, document);
			}
			result++;
		}
		return result;
	}

	/**
	 * Scans the configuration's password reset templates, typed against {@code admin.User}.
	 *
	 * @param scan the scan
	 * @param persistence the persistence
	 * @return the number of rows scanned
	 */
	private static int scanConfigurations(@Nonnull Scan scan, @Nonnull Persistence persistence) {
		Document user = scan.customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(scan.customer, AppConstants.USER_DOCUMENT_NAME);
		int result = 0;
		for (Bean row : query(persistence, AppConstants.CONFIGURATION_DOCUMENT_NAME, CONFIGURATION_FIELDS).projectedResults()) {
			Row scanned = scan.row(AppConstants.CONFIGURATION_DOCUMENT_NAME, row);
			for (String field : CONFIGURATION_FIELDS) {
				scanned.message(field, user);
			}
			result++;
		}
		return result;
	}

	/**
	 * Scans the stored report templates: the expression of each {@code <@format>} directive, untyped, and the
	 * template's FreeMarker member accesses ({@link FreemarkerReportUtil#refusedMembers}).
	 *
	 * @param scan the scan
	 * @param persistence the persistence
	 * @return the number of rows scanned
	 * @throws IllegalStateException when FreeMarker is not initialised, or its version cannot be checked: the scan fails
	 * 			rather than report stored templates as clean
	 */
	private static int scanReportTemplates(@Nonnull Scan scan, @Nonnull Persistence persistence) {
		DocumentQuery query = query(persistence, AppConstants.REPORT_TEMPLATE_DOCUMENT_NAME, List.of(TEMPLATE));
		query.addBoundProjection(AppConstants.TEMPLATE_NAME_ATTRIBUTE_NAME);
		int result = 0;
		for (Bean row : query.projectedResults()) {
			Row scanned = scan.row(AppConstants.REPORT_TEMPLATE_DOCUMENT_NAME, row);
			String template = scanned.text(TEMPLATE);
			if (template != null) {
				Matcher directive = FORMAT_EXPRESSION.matcher(template);
				while (directive.find()) {
					scanned.message(TEMPLATE, directive.group(2), null);
				}
				String templateName = scanned.text(AppConstants.TEMPLATE_NAME_ATTRIBUTE_NAME);
				for (String member : FreemarkerReportUtil.refusedMembers((templateName == null) ? "" : templateName, template)) {
					scanned.refuse(TEMPLATE, member);
				}
			}
			result++;
		}
		return result;
	}

	/**
	 * Scans the export columns' expressions, typed against their import's document.
	 *
	 * @param scan the scan
	 * @param persistence the persistence
	 * @return the number of rows scanned
	 */
	private static int scanImportExportColumns(@Nonnull Scan scan, @Nonnull Persistence persistence) {
		DocumentQuery query = query(persistence, "ImportExportColumn", List.of(BINDING_EXPRESSION));
		query.addBoundProjection(BindUtil.createCompoundBinding(ChildBean.PARENT_NAME, AppConstants.MODULE_NAME_ATTRIBUTE_NAME), MODULE_ALIAS);
		query.addBoundProjection(BindUtil.createCompoundBinding(ChildBean.PARENT_NAME, AppConstants.DOCUMENT_NAME_ATTRIBUTE_NAME), DOCUMENT_ALIAS);
		int result = 0;
		for (Bean row : query.projectedResults()) {
			Row scanned = scan.row("ImportExportColumn", row);
			scanned.message(BINDING_EXPRESSION, scanned.document(MODULE_ALIAS, DOCUMENT_ALIAS));
			result++;
		}
		return result;
	}

	/**
	 * Scans the tags' conditions, typed as conditions against the tag action's document.
	 *
	 * @param scan the scan
	 * @param persistence the persistence
	 * @return the number of rows scanned
	 */
	private static int scanTags(@Nonnull Scan scan, @Nonnull Persistence persistence) {
		DocumentQuery query = query(persistence, AppConstants.TAG_DOCUMENT_NAME, List.of(DOCUMENT_CONDITION));
		query.addBoundProjection("actionModuleName", MODULE_ALIAS);
		query.addBoundProjection("actionDocumentName", DOCUMENT_ALIAS);
		int result = 0;
		for (Bean row : query.projectedResults()) {
			Row scanned = scan.row(AppConstants.TAG_DOCUMENT_NAME, row);
			String condition = scanned.text(DOCUMENT_CONDITION);
			if (condition != null) {
				// a condition is one expression, plain or negated, as BindUtil.evaluateConditionData reads it
				if (BindUtil.isNegatedSkyveExpression(condition)) {
					condition = condition.substring(3);
				}
				if (BindUtil.isSkyveExpression(condition)) {
					scanned.part(DOCUMENT_CONDITION, condition, scanned.document(MODULE_ALIAS, DOCUMENT_ALIAS), GateType.BOOLEAN);
				}
			}
			result++;
		}
		return result;
	}

	/**
	 * Makes a query of an admin document projecting its bizId and the given fields, in bizId order.
	 *
	 * @param persistence the persistence
	 * @param documentName the admin document's name
	 * @param fields the fields to project
	 * @return the query
	 */
	private static @Nonnull DocumentQuery query(@Nonnull Persistence persistence, @Nonnull String documentName, @Nonnull List<String> fields) {
		DocumentQuery result = persistence.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, documentName);
		result.addBoundProjection(Bean.DOCUMENT_ID);
		for (String field : fields) {
			result.addBoundProjection(field);
		}
		result.addBoundOrdering(Bean.DOCUMENT_ID);
		return result;
	}

	/**
	 * One run of the scan: the gate, the customer, the log and the number of rows refused so far.
	 */
	private static final class Scan {
		/** The gate. */
		private final @Nonnull ExpressionGate gate;
		/** The customer whose metadata types the expressions. */
		private final @Nonnull Customer customer;
		/** The log. */
		private final @Nonnull List<String> log;
		/** The number of rows with at least one refusal. */
		private int refusedRows = 0;

		/**
		 * Creates a scan.
		 *
		 * @param gate the gate
		 * @param customer the customer
		 * @param log the log
		 */
		private Scan(@Nonnull ExpressionGate gate, @Nonnull Customer customer, @Nonnull List<String> log) {
			this.gate = gate;
			this.customer = customer;
			this.log = log;
		}

		/**
		 * Starts scanning a row.
		 *
		 * @param documentName the admin document's name
		 * @param row the row's projection
		 * @return the row
		 */
		private @Nonnull Row row(@Nonnull String documentName, @Nonnull Bean row) {
			return new Row(this, AppConstants.ADMIN_MODULE_NAME + '.' + documentName, row);
		}
	}

	/**
	 * One row being scanned.
	 */
	private static final class Row {
		/** The scan. */
		private final @Nonnull Scan scan;
		/** The row's document, as {@code module.Document}. */
		private final @Nonnull String documentName;
		/** The row's projection. */
		private final @Nonnull Bean projection;
		/** Whether the row has had a refusal. */
		private boolean refused = false;

		/**
		 * Creates a row.
		 *
		 * @param scan the scan
		 * @param documentName the row's document
		 * @param projection the row's projection
		 */
		private Row(@Nonnull Scan scan, @Nonnull String documentName, @Nonnull Bean projection) {
			this.scan = scan;
			this.documentName = documentName;
			this.projection = projection;
		}

		/**
		 * Returns a projected text.
		 *
		 * @param alias the projection's alias
		 * @return the text, or {@code null}
		 */
		private @Nullable String text(@Nonnull String alias) {
			return (String) BindUtil.get(projection, alias);
		}

		/**
		 * Returns the document a row names by module and document name. A row that names one the customer does not have
		 * is refused, as formatting it against its beans fails, and its expressions are checked untyped.
		 *
		 * @param moduleAlias the projected alias of the module's name
		 * @param documentAlias the projected alias of the document's name
		 * @return the document, or {@code null} when the row names none or one that does not exist
		 */
		private @Nullable Document document(@Nonnull String moduleAlias, @Nonnull String documentAlias) {
			String moduleName = text(moduleAlias);
			String namedDocumentName = text(documentAlias);
			if ((moduleName == null) || (namedDocumentName == null)) {
				return null;
			}
			Customer customer = scan.customer;
			try {
				return customer.getModule(moduleName).getDocument(customer, namedDocumentName);
			}
			catch (RuntimeException e) {
				refuse(documentAlias, "It names document " + moduleName + '.' + namedDocumentName + ", which cannot be found: " + e.getMessage());
				return null;
			}
		}

		/**
		 * Scans a projected field's text as a message of {@code {...}} parts.
		 *
		 * @param field the field
		 * @param document the document that types {@code bean}, or {@code null} to check untyped
		 */
		private void message(@Nonnull String field, @Nullable Document document) {
			String text = text(field);
			if (text != null) {
				message(field, text, document);
			}
		}

		/**
		 * Scans a text as a message of {@code {...}} parts, read as {@code BindUtil.formatMessage} reads them: a part
		 * starts at a brace not escaped with a backslash and ends at the next closing brace.
		 *
		 * @param field the field the text is in
		 * @param text the text
		 * @param document the document that types {@code bean}, or {@code null} to check untyped
		 */
		private void message(@Nonnull String field, @Nonnull String text, @Nullable Document document) {
			int open = nextOpeningBrace(text, 0);
			while (open >= 0) {
				int close = text.indexOf('}', open);
				if (close < 0) {
					refuse(field, "The '{' at position " + (open + 1) + " has no closing '}'");
					return;
				}
				part(field, text.substring(open, close + 1), document, null);
				open = nextOpeningBrace(text, close + 1);
			}
		}

		/**
		 * Returns the position of the next opening brace not escaped with a backslash.
		 *
		 * @param text the text
		 * @param from the position to look from
		 * @return the position, or -1 when there is none
		 */
		private static int nextOpeningBrace(@Nonnull String text, int from) {
			int result = text.indexOf('{', from);
			while ((result > 0) && (text.charAt(result - 1) == '\\')) {
				result = text.indexOf('{', result + 1);
			}
			return result;
		}

		/**
		 * Checks one {@code {...}} part with the gate in the data mode when it is an {@code el} or {@code rtel}
		 * expression, after its prefix and before its format suffix, as {@code ExpressionEvaluator} reads it.
		 *
		 * @param field the field the part is in
		 * @param part the part, with its braces
		 * @param document the document that types {@code bean}, or {@code null} to check untyped
		 * @param target the type the expression must have, or {@code null} for any
		 */
		private void part(@Nonnull String field, @Nonnull String part, @Nullable Document document, @Nullable GateType target) {
			String withoutSuffix = part.substring(1, part.length() - 1);
			int pipe = withoutSuffix.lastIndexOf('|');
			if (pipe >= 0) {
				withoutSuffix = withoutSuffix.substring(0, pipe);
			}
			int colon = withoutSuffix.indexOf(':');
			if (colon < 0) {
				return;
			}
			String prefix = withoutSuffix.substring(0, colon).trim();
			if (ELExpressionEvaluator.EL_PREFIX.equals(prefix) || ELExpressionEvaluator.RTEL_PREFIX.equals(prefix)) {
				String expression = withoutSuffix.substring(colon + 1).trim();
				GateResult result = scan.gate.check(expression, GateContext.data(scan.customer, document, target));
				for (GateProblem problem : result.problems()) {
					refuse(field, refusal(part, expression, problem));
				}
			}
		}

		/**
		 * Describes a refusal of an expression: where it is, the rule, the gate's message, and the replacement of the
		 * span when there is one.
		 *
		 * @param part the part the expression is in, with its braces
		 * @param expression the expression the gate checked
		 * @param problem the problem
		 * @return the description
		 */
		private static @Nonnull String refusal(@Nonnull String part, @Nonnull String expression, @Nonnull GateProblem problem) {
			StringBuilder result = new StringBuilder(128);
			result.append(part).append(" at line ").append(problem.line()).append(", column ").append(problem.column());
			result.append(" (").append(problem.rule()).append("): ").append(problem.message());
			String replacement = problem.replacement();
			if (replacement != null) {
				int start = Math.min(problem.offset(), expression.length());
				int end = Math.min(start + problem.length(), expression.length());
				result.append(" Replace \"").append(expression, start, end).append("\" with \"").append(replacement).append("\".");
			}
			return result.toString();
		}

		/**
		 * Writes a refusal of the row to the log, counting the row once.
		 *
		 * @param field the field
		 * @param reason the reason
		 */
		private void refuse(@Nonnull String field, @Nonnull String reason) {
			if (! refused) {
				refused = true;
				scan.refusedRows++;
			}
			scan.log.add(documentName + ' ' + projection.getBizId() + ' ' + field + ": " + reason);
		}
	}

	/**
	 * Runs the scan once at startup after an upgrade: for each customer that has no complete run of this release's scan
	 * in its job history ({@code admin.Job}), the scan is run as a job of the customer's, by a super user. A run's
	 * display name ends with the release ({@link #RELEASE_SUFFIX}), so the first startup of a new release, or of a new
	 * installation, scans, and later startups do not. Deleting the job history makes the next startup scan again.
	 *
	 * <p>Scheduled by {@code QuartzJobScheduler.validateMetaData()} when this instance schedules jobs.
	 */
	public static final class AfterUpgrade implements org.quartz.Job {
		/** The name and id of the super user a startup scan runs as, which its job history row records. */
		static final String USER_NAME = "expressionScan";

		/**
		 * Schedules the scan for each customer whose job history has no complete run of this release's.
		 *
		 * @param context the job's context; unused
		 * @throws JobExecutionException naming every customer whose check or scheduling failed, with the first failure as
		 * 			its cause and the others suppressed by it
		 */
		@Override
		public void execute(@Nullable JobExecutionContext context) throws JobExecutionException {
			List<String> failures = new ArrayList<>();
			Exception cause = null;
			for (String customerName : ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames()) {
				try {
					scanIfNotScanned(customerName);
				}
				catch (Exception e) {
					failures.add(customerName + ": " + e.getMessage());
					if (cause == null) {
						cause = e;
					}
					else {
						cause.addSuppressed(e);
					}
				}
			}
			if (cause != null) {
				throw new JobExecutionException("Could not start the expression scan of " + failures.size() + " customer(s):\n" +
													String.join("\n", failures),
												cause);
			}
		}

		/**
		 * Runs the scan for a customer, as a job, unless its job history has a complete run of this release's.
		 *
		 * @param customerName the customer
		 */
		static void scanIfNotScanned(@Nonnull String customerName) {
			SuperUser user = new SuperUser();
			user.setCustomerName(customerName);
			user.setName(USER_NAME);
			user.setId(USER_NAME);
			AbstractPersistence persistence = AbstractPersistence.get();
			try {
				persistence.setUser(user);
				persistence.begin();
				if (scanned(persistence)) {
					SCAN_LOGGER.info("The stored expressions of customer {} were scanned for Skyve {} already", customerName, UtilImpl.SKYVE_VERSION);
				}
				else {
					JobMetaData job = user.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getJob(JOB_NAME);
					EXT.getJobScheduler().runOneShotJob(job, null, user);
					SCAN_LOGGER.info("Scanning the stored expressions of customer {} for Skyve {}", customerName, UtilImpl.SKYVE_VERSION);
				}
			}
			finally {
				try {
					persistence.rollback();
				}
				finally {
					persistence.commit(true);
				}
			}
		}

		/**
		 * Tells whether the persistence user's customer has a complete run of this release's scan in its job history.
		 *
		 * @param persistence the persistence
		 * @return {@code true} if it has
		 */
		static boolean scanned(@Nonnull Persistence persistence) {
			DocumentQuery query = persistence.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, AppConstants.JOB_DOCUMENT_NAME);
			query.getFilter().addLike(AppConstants.DISPLAY_NAME_ATTRIBUTE_NAME, '%' + RELEASE_SUFFIX);
			query.getFilter().addEquals(AppConstants.STATUS_ATTRIBUTE_NAME, JobStatus.complete.toString());
			query.addBoundProjection(Bean.DOCUMENT_ID);
			query.setFirstResult(0).setMaxResults(1);
			return ! query.projectedResults().isEmpty();
		}
	}
}
