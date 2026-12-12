package org.skyve.impl.job;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;

import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.bind.ExpressionSelfTest;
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
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.persistence.DocumentFilter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Lists the stored rows of the current customer whose expressions the expression gate refuses ({@link ExpressionGate},
 * in the data mode), in the job's log: for each refused part, the row's document and bizId, the field and an excerpt
 * of the part, then for each problem where it is in the expression, the rule, the gate's message and its replacement. A
 * row with nothing refused writes nothing; the log ends with the number of rows scanned of each document and the number
 * refused.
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
 * <p>The log shows stored text, so it is bounded: each part is echoed once, as an excerpt of at most
 * {@value #EXCERPT_LENGTH} characters around its first problem; every echoed text has its control and line
 * characters written out as {@code <U+XXXX>}, so that it cannot start a line of its own; and after
 * {@value #MAX_LISTED_REFUSALS} refusals the rest are counted, not listed. The totals and the log's first
 * {@value #MAX_SERVER_LOG_LINES} lines also go to the application log, at WARN when a row is refused and at INFO when
 * none is, as the job's log is read in Admin, Jobs, which only the JobMaintainer role has. When the EL implementation
 * failed Skyve's expression self-test at startup ({@link ExpressionSelfTest}), both logs say that every expression
 * from data is refused when it runs, whatever the scan finds, and the application log's line is a WARN.
 *
 * <p>Every row of the customer is read, whoever runs the job ({@link DocumentPermissionScope#customer}). Nothing is
 * changed. The run's display name ends with the Skyve release it scanned for, which is how {@link AfterUpgrade} knows
 * that a release has been scanned.
 *
 * <p>Complexity: time linear in the stored text scanned, as the gate is; memory of one row at a time, as the rows are
 * iterated, not loaded, plus the log, which the limits above bound.
 *
 * <p>It runs from the Control Panel, from a job schedule, and once at startup after an upgrade ({@link AfterUpgrade}).
 */
public class ExpressionScanJob extends Job {
	/** The job's name in the admin module. */
	public static final String JOB_NAME = "jExpressionScan";

	/** The end of a run's display name: the Skyve release whose gate it scanned with. */
	static final String RELEASE_SUFFIX = " (Skyve " + UtilImpl.SKYVE_VERSION + ")";

	/** The most refusals listed in the job's log; the rest are counted. */
	static final int MAX_LISTED_REFUSALS = 1000;
	/** The most characters of a part, or of a span or replacement, that the log echoes. */
	static final int EXCERPT_LENGTH = 200;
	/** The most characters of a message or a reason that the log writes. */
	static final int MAX_MESSAGE_LENGTH = 1000;
	/** The most lines of the job's log that the application log repeats. */
	static final int MAX_SERVER_LOG_LINES = 20;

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
	/** The name of the FreeMarker directive whose {@code expression} parameter is a message, after its {@code <@} or {@code [@}. */
	private static final String FORMAT_DIRECTIVE = "@format";
	/** The name of the {@code <@format>} directive's parameter that holds a message. */
	private static final String EXPRESSION_PARAMETER = "expression";
	/** What marks the start or end of an excerpt cut from a longer text. */
	private static final char ELLIPSIS = '\u2026';

	/** Logs the startup check and each scan's totals. */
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
	 * Scans the stored expressions of the persistence user's customer with a gate, and writes the totals and the first
	 * lines of the log to the application log: at WARN when a row is refused or the EL implementation failed its
	 * self-test, at INFO otherwise.
	 *
	 * @param gate the gate
	 * @param persistence the persistence, reading every row of the customer
	 * @param log the log to write the release, the refusals and the totals to
	 * @return what was written to the application log
	 */
	static @Nonnull String scan(@Nonnull ExpressionGate gate, @Nonnull Persistence persistence, @Nonnull List<String> log) {
		log.add("Expression scan for Skyve " + UtilImpl.SKYVE_VERSION);
		Customer customer = persistence.getUser().getCustomer();
		Scan scan = new Scan(gate, customer, log);
		int communications = scanCommunications(scan, persistence);
		int configurations = scanConfigurations(scan, persistence);
		int templates = scanReportTemplates(scan, persistence);
		int columns = scanImportExportColumns(scan, persistence);
		int tags = scanTags(scan, persistence);
		if (scan.unlisted > 0) {
			log.add("and " + scan.unlisted + " more refusal(s), not listed");
		}
		String totals = "Scanned " + communications + " communication(s), " + configurations + " configuration(s), " +
							templates + " report template(s), " + columns + " import/export column(s) and " + tags + " tag(s)";
		log.add(totals);
		log.add(scan.refusedRows + " row(s) refused");
		String selfTest = ExpressionSelfTest.failure();
		String refusedWhenRun = (selfTest == null) ?
									null :
									"Whatever this scan finds, every expression from data is refused when it runs, as " +
										"the EL implementation failed Skyve's expression self-test at startup: " + selfTest;
		if (refusedWhenRun != null) {
			log.add(refusedWhenRun);
		}

		String result = "Expression scan of customer " + customer.getName() + " for Skyve " + UtilImpl.SKYVE_VERSION + ": ";
		if (scan.refusedRows == 0) {
			result += "nothing refused. " + totals + '.';
		}
		else {
			result += scan.refusedRows + " row(s) refused, with " + scan.refusals + " refusal(s). " + totals + ". " +
						"Every refusal is in the scan's job log, in Admin, Jobs, which the JobMaintainer role reads. " +
						"Its first lines:\n" + String.join("\n", scan.serverLines);
		}
		if (refusedWhenRun != null) {
			result += '\n' + refusedWhenRun;
		}
		if ((scan.refusedRows == 0) && (refusedWhenRun == null)) {
			SCAN_LOGGER.info(result);
		}
		else {
			SCAN_LOGGER.warn(result);
		}
		return result;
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
		return forEachRow(query, row -> {
			Row scanned = scan.row(AppConstants.COMMUNICATION_DOCUMENT_NAME, row);
			Document document = scanned.document(MODULE_ALIAS, DOCUMENT_ALIAS);
			for (String field : COMMUNICATION_FIELDS) {
				scanned.message(field, document);
			}
		});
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
		return forEachRow(query(persistence, AppConstants.CONFIGURATION_DOCUMENT_NAME, CONFIGURATION_FIELDS), row -> {
			Row scanned = scan.row(AppConstants.CONFIGURATION_DOCUMENT_NAME, row);
			for (String field : CONFIGURATION_FIELDS) {
				scanned.message(field, user);
			}
		});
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
		return forEachRow(query, row -> {
			Row scanned = scan.row(AppConstants.REPORT_TEMPLATE_DOCUMENT_NAME, row);
			String template = scanned.text(TEMPLATE);
			if (template != null) {
				for (String expression : formatExpressions(template)) {
					scanned.message(TEMPLATE, expression, null);
				}
				String templateName = scanned.text(AppConstants.TEMPLATE_NAME_ATTRIBUTE_NAME);
				for (String member : FreemarkerReportUtil.refusedMembers((templateName == null) ? "" : templateName, template)) {
					scanned.refuse(TEMPLATE, member);
				}
			}
		});
	}

	/**
	 * Returns the {@code expression} parameter of each {@code <@format>} directive of a FreeMarker template, in angle or
	 * square bracket syntax, given as a quoted string, as the template has it (a FreeMarker escape in it is not
	 * undone). A directive's parameters end at its {@code >} or {@code ]} outside a quoted string.
	 *
	 * <p>Complexity: O(n) in the template's length; each character is read at most twice, as the search for the next
	 * directive goes on from where the last one's parameters end.
	 *
	 * @param template the template
	 * @return the parameters' texts, in order; never {@code null}
	 */
	static @Nonnull List<String> formatExpressions(@Nonnull String template) {
		List<String> result = new ArrayList<>();
		int length = template.length();
		int at = nextFormatDirective(template, 0);
		while (at >= 0) {
			int end = directiveEnd(template, at, result);
			at = (end < length) ? nextFormatDirective(template, end) : -1;
		}
		return result;
	}

	/**
	 * Reads a {@code <@format>} directive's parameters, adding its {@code expression} parameter's text to a list.
	 *
	 * @param template the template
	 * @param from the position after the directive's name
	 * @param result the list to add the parameter's text to
	 * @return the position after the {@code >} or {@code ]} that ends the parameters, or past the template's end when
	 * 			nothing ends them
	 */
	private static int directiveEnd(@Nonnull String template, int from, @Nonnull List<String> result) {
		int length = template.length();
		int i = from;
		boolean ended = false;
		while ((i < length) && (! ended)) {
			char c = template.charAt(i);
			if ((c == '>') || (c == ']')) {
				ended = true;
			}
			else if ((c == '"') || (c == '\'')) {
				int close = closingQuote(template, i);
				i = (close < 0) ? length : close;
			}
			else if (startsWord(template, i, EXPRESSION_PARAMETER)) {
				i = expressionParameter(template, i + EXPRESSION_PARAMETER.length(), result);
			}
			i++;
		}
		return i;
	}

	/**
	 * Returns the position after the name of the next {@code <@format} or {@code [@format} directive.
	 *
	 * @param template the template
	 * @param from the position to look from
	 * @return the position after its name, or -1 when there is none
	 */
	private static int nextFormatDirective(@Nonnull String template, int from) {
		int length = template.length();
		int result = template.indexOf(FORMAT_DIRECTIVE, from);
		while (result >= 0) {
			int end = result + FORMAT_DIRECTIVE.length();
			char before = (result > 0) ? template.charAt(result - 1) : ' ';
			if (((before == '<') || (before == '[')) &&
					((end == length) || (! Character.isJavaIdentifierPart(template.charAt(end))))) {
				return end;
			}
			result = template.indexOf(FORMAT_DIRECTIVE, end);
		}
		return result;
	}

	/**
	 * Returns the position of the quote that closes the FreeMarker string opened at a position, stepping over a
	 * backslash and the character it escapes.
	 *
	 * @param template the template
	 * @param open the position of the opening quote
	 * @return the position of the closing quote, or -1 when the string is not closed
	 */
	private static int closingQuote(@Nonnull String template, int open) {
		char quote = template.charAt(open);
		int length = template.length();
		int i = open + 1;
		while (i < length) {
			char c = template.charAt(i);
			if (c == quote) {
				return i;
			}
			i += (c == '\\') ? 2 : 1;
		}
		return -1;
	}

	/**
	 * Tells whether a word starts at a position: the text there, not preceded or followed by a name character.
	 *
	 * @param template the template
	 * @param at the position
	 * @param word the word
	 * @return {@code true} if it does
	 */
	private static boolean startsWord(@Nonnull String template, int at, @Nonnull String word) {
		int end = at + word.length();
		return template.startsWith(word, at) &&
				((at == 0) || (! Character.isJavaIdentifierPart(template.charAt(at - 1)))) &&
				((end == template.length()) || (! Character.isJavaIdentifierPart(template.charAt(end))));
	}

	/**
	 * Reads {@code = "..."} after the {@code expression} parameter's name, adding the quoted text to the result.
	 *
	 * @param template the template
	 * @param from the position after the parameter's name
	 * @param result the texts found so far
	 * @return the position of the last character read: the closing quote, the one before what is not
	 * 			{@code = "..."}, or the template's last position when the quoted text is not closed
	 */
	private static int expressionParameter(@Nonnull String template, int from, @Nonnull List<String> result) {
		int length = template.length();
		int i = skipWhitespace(template, from);
		if ((i < length) && (template.charAt(i) == '=')) {
			i = skipWhitespace(template, i + 1);
			if (i < length) {
				char c = template.charAt(i);
				if ((c == '"') || (c == '\'')) {
					int close = closingQuote(template, i);
					if (close < 0) {
						return length - 1;
					}
					result.add(template.substring(i + 1, close));
					return close;
				}
			}
		}
		return i - 1;
	}

	/**
	 * Returns the position of the first character that is not whitespace.
	 *
	 * @param template the template
	 * @param from the position to look from
	 * @return the position, or the template's length when there is none
	 */
	private static int skipWhitespace(@Nonnull String template, int from) {
		int length = template.length();
		int i = from;
		while ((i < length) && Character.isWhitespace(template.charAt(i))) {
			i++;
		}
		return i;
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
		return forEachRow(query, row -> {
			Row scanned = scan.row("ImportExportColumn", row);
			scanned.message(BINDING_EXPRESSION, scanned.document(MODULE_ALIAS, DOCUMENT_ALIAS));
		});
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
		return forEachRow(query, row -> {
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
		});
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
	 * Runs a query and gives each row to an action, one at a time, holding no more than one row in memory.
	 *
	 * @param query the query
	 * @param action what to do with each row
	 * @return the number of rows
	 */
	static int forEachRow(@Nonnull DocumentQuery query, @Nonnull Consumer<Bean> action) {
		int result = 0;
		try (AutoClosingIterable<Bean> rows = query.projectedIterable()) {
			for (Bean row : rows) {
				action.accept(row);
				result++;
			}
		}
		catch (RuntimeException e) {
			throw e;
		}
		catch (Exception e) {
			// only closing the rows throws a checked exception
			throw new IllegalStateException("Could not close the rows of the expression scan", e);
		}
		return result;
	}

	/**
	 * Returns text from a stored row as the log shows it: cut to a number of characters with an ellipsis, and with its
	 * control, format, line and paragraph separator characters, and lone surrogates, written as {@code <U+XXXX>}, as
	 * the gate shows text it echoes.
	 *
	 * @param text the text
	 * @param limit the most characters to keep
	 * @return the text to show; never {@code null}
	 */
	static @Nonnull String shown(@Nonnull String text, int limit) {
		if (text.length() <= limit) {
			return escaped(text);
		}
		return escaped(text.substring(0, pairEnd(text, limit))) + ELLIPSIS;
	}

	/**
	 * Returns an excerpt of a part around a position: the whole part when it is at most {@value #EXCERPT_LENGTH}
	 * characters, else {@value #EXCERPT_LENGTH} characters with the position near the middle, marked with an ellipsis
	 * where it is cut, as {@link #shown} writes it.
	 *
	 * @param part the part
	 * @param at the position in the part to keep
	 * @return the excerpt; never {@code null}
	 */
	static @Nonnull String excerpt(@Nonnull String part, int at) {
		int length = part.length();
		if (length <= EXCERPT_LENGTH) {
			return escaped(part);
		}
		int end = Math.min(length, Math.max(0, at - (EXCERPT_LENGTH / 2)) + EXCERPT_LENGTH);
		int start = pairStart(part, end - EXCERPT_LENGTH);
		end = pairEnd(part, end);
		StringBuilder result = new StringBuilder(EXCERPT_LENGTH + 16);
		if (start > 0) {
			result.append(ELLIPSIS);
		}
		result.append(escaped(part.substring(start, end)));
		if (end < length) {
			result.append(ELLIPSIS);
		}
		return result.toString();
	}

	/**
	 * Moves the end of a cut back by one when it would split a surrogate pair.
	 *
	 * @param text the text
	 * @param end the end of the cut, exclusive, at least 1
	 * @return the end
	 */
	private static int pairEnd(@Nonnull String text, int end) {
		return ((end < text.length()) && Character.isHighSurrogate(text.charAt(end - 1))) ? end - 1 : end;
	}

	/**
	 * Moves the start of a cut on by one when it would split a surrogate pair.
	 *
	 * @param text the text
	 * @param start the start of the cut
	 * @return the start
	 */
	private static int pairStart(@Nonnull String text, int start) {
		return ((start > 0) && Character.isLowSurrogate(text.charAt(start))) ? start + 1 : start;
	}

	/**
	 * Returns text with each control, format, line or paragraph separator character, and each lone surrogate, written
	 * as {@code <U+XXXX>}.
	 *
	 * @param text the text
	 * @return the text with those characters written out; never {@code null}
	 */
	private static @Nonnull String escaped(@Nonnull String text) {
		StringBuilder result = null;
		int length = text.length();
		int i = 0;
		while (i < length) {
			int codePoint = text.codePointAt(i);
			int count = Character.charCount(codePoint);
			if (hidden(codePoint)) {
				if (result == null) {
					result = new StringBuilder(length + 16).append(text, 0, i);
				}
				result.append(String.format("<U+%04X>", Integer.valueOf(codePoint)));
			}
			else if (result != null) {
				result.append(text, i, i + count);
			}
			i += count;
		}
		return (result == null) ? text : result.toString();
	}

	/**
	 * Tells whether a character is one {@link #escaped(String)} writes out.
	 *
	 * @param codePoint the character
	 * @return {@code true} for a control, format, line or paragraph separator, or lone surrogate character
	 */
	private static boolean hidden(int codePoint) {
		if (Character.isISOControl(codePoint)) {
			return true;
		}
		int type = Character.getType(codePoint);
		return (type == Character.FORMAT) ||
				(type == Character.LINE_SEPARATOR) ||
				(type == Character.PARAGRAPH_SEPARATOR) ||
				(type == Character.SURROGATE);
	}

	/**
	 * One run of the scan: the gate, the customer, the log, and the counts of rows and refusals so far.
	 */
	private static final class Scan {
		/** The gate. */
		private final @Nonnull ExpressionGate gate;
		/** The customer whose metadata types the expressions. */
		private final @Nonnull Customer customer;
		/** The log. */
		private final @Nonnull List<String> log;
		/** The first lines written to the log, for the application log. */
		private final @Nonnull List<String> serverLines = new ArrayList<>(MAX_SERVER_LOG_LINES);
		/** The number of rows with at least one refusal. */
		private int refusedRows = 0;
		/** The number of refusals. */
		private int refusals = 0;
		/** The number of refusals counted and not listed. */
		private int unlisted = 0;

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

		/**
		 * Counts a refusal, and tells whether it is listed: the first {@value ExpressionScanJob#MAX_LISTED_REFUSALS} are.
		 *
		 * @return {@code true} if the refusal is to be written to the log
		 */
		private boolean listed() {
			refusals++;
			if (refusals > MAX_LISTED_REFUSALS) {
				unlisted++;
				return false;
			}
			return true;
		}

		/**
		 * Writes a line to the log, keeping the first lines for the application log.
		 *
		 * @param line the line
		 */
		private void write(@Nonnull String line) {
			log.add(line);
			if (serverLines.size() < MAX_SERVER_LOG_LINES) {
				serverLines.add(line);
			}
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
		 * is refused, as formatting it against its beans fails, and its expressions are checked untyped. A row whose
		 * module or document name is empty names none, as the evaluator reads a bean that names none.
		 *
		 * @param moduleAlias the projected alias of the module's name
		 * @param documentAlias the projected alias of the document's name
		 * @return the document, or {@code null} when the row names none or one that does not exist
		 */
		private @Nullable Document document(@Nonnull String moduleAlias, @Nonnull String documentAlias) {
			String moduleName = text(moduleAlias);
			String namedDocumentName = text(documentAlias);
			// as the evaluator types a bean that names no module or document, empty or not
			if ((moduleName == null) || (namedDocumentName == null) || moduleName.isEmpty() || namedDocumentName.isEmpty()) {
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
		 * expression, after its prefix and before its format suffix, as {@code ExpressionEvaluator} reads it. A refused
		 * part is written once, as an excerpt around its first problem, then each problem on a line of its own.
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
				// the expression is what follows the colon, trimmed; the part has the opening brace before it
				int length = withoutSuffix.length();
				int start = colon + 1;
				while ((start < length) && (withoutSuffix.charAt(start) <= ' ')) {
					start++;
				}
				check(field, part, withoutSuffix.substring(start).trim(), 1 + start, document, target);
			}
		}

		/**
		 * Checks a part's expression with the gate in the data mode, and writes the part once, as an excerpt around its
		 * first problem, then each problem on a line of its own.
		 *
		 * @param field the field the part is in
		 * @param part the part, with its braces
		 * @param expression the part's expression
		 * @param offset where the expression starts in the part
		 * @param document the document that types {@code bean}, or {@code null} to check untyped
		 * @param target the type the expression must have, or {@code null} for any
		 */
		private void check(@Nonnull String field,
							@Nonnull String part,
							@Nonnull String expression,
							int offset,
							@Nullable Document document,
							@Nullable GateType target) {
			GateResult result = scan.gate.check(expression, GateContext.data(scan.customer, document, target));
			boolean echoed = false;
			for (GateProblem problem : result.problems()) {
				countRow();
				if (scan.listed()) {
					if (! echoed) {
						scan.write(prefix(field) + excerpt(part, offset + problem.offset()));
						echoed = true;
					}
					scan.write(problem(expression, problem));
				}
			}
		}

		/**
		 * Describes a problem of an expression: where it is in the expression, the rule, the gate's message, and the
		 * replacement of the span when there is one.
		 *
		 * @param expression the expression the gate checked
		 * @param problem the problem
		 * @return the description, indented under the part it is in
		 */
		private static @Nonnull String problem(@Nonnull String expression, @Nonnull GateProblem problem) {
			StringBuilder result = new StringBuilder(128);
			result.append("  at line ").append(problem.line()).append(", column ").append(problem.column()).append(" of the expression (");
			result.append(shown(problem.rule(), EXCERPT_LENGTH)).append("): ").append(shown(problem.message(), MAX_MESSAGE_LENGTH));
			String replacement = problem.replacement();
			if (replacement != null) {
				int start = Math.min(problem.offset(), expression.length());
				int end = Math.min(start + problem.length(), expression.length());
				result.append(" Replace \"").append(shown(expression.substring(start, end), EXCERPT_LENGTH))
						.append("\" with \"").append(shown(replacement, EXCERPT_LENGTH)).append("\".");
			}
			return result.toString();
		}

		/**
		 * Writes a refusal of the row to the log, on one line, counting the row once.
		 *
		 * @param field the field
		 * @param reason the reason, which may hold stored text
		 */
		private void refuse(@Nonnull String field, @Nonnull String reason) {
			countRow();
			if (scan.listed()) {
				scan.write(prefix(field) + shown(reason, MAX_MESSAGE_LENGTH));
			}
		}

		/**
		 * Counts the row as refused, once.
		 */
		private void countRow() {
			if (! refused) {
				refused = true;
				scan.refusedRows++;
			}
		}

		/**
		 * Returns what starts a line about a field of the row: the document, the bizId and the field.
		 *
		 * @param field the field
		 * @return {@code module.Document bizId field: }
		 */
		private @Nonnull String prefix(@Nonnull String field) {
			return documentName + ' ' + projection.getBizId() + ' ' + field + ": ";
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
			DocumentFilter filter = query.getFilter();
			filter.addLike(AppConstants.DISPLAY_NAME_ATTRIBUTE_NAME, '%' + RELEASE_SUFFIX);
			filter.addEquals(AppConstants.STATUS_ATTRIBUTE_NAME, JobStatus.complete.toString());
			query.addBoundProjection(Bean.DOCUMENT_ID);
			query.setFirstResult(0).setMaxResults(1);
			return forEachRow(query, row -> { /* one row is enough */ }) > 0;
		}
	}
}
