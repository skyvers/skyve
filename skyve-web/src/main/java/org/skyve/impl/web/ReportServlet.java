package org.skyve.impl.web;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.security.Principal;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.skyve.EXT;
import org.skyve.content.MimeType;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.generate.jasperreports.DesignSpecification;
import org.skyve.impl.generate.jasperreports.JasperReportRenderer;
import org.skyve.impl.generate.jasperreports.ReportDesignGenerator;
import org.skyve.impl.generate.jasperreports.ReportDesignGeneratorFactory;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.report.jasperreports.JasperReportUtil;
import org.skyve.impl.report.jasperreports.ReportDesignParameters;
import org.skyve.impl.report.jasperreports.ReportDesignParameters.ColumnAlignment;
import org.skyve.impl.report.jasperreports.ReportDesignParameters.ReportColumn;
import org.skyve.impl.report.jasperreports.ReportDesignParameters.ReportStyle;
import org.skyve.impl.report.jasperreports.SkyveDataSource;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.impl.snapshot.SmartClientFilterOperator;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.smartclient.SmartClientListServlet;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.report.ReportFormat;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.util.logging.Category;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.ServletException;
import jakarta.servlet.ServletOutputStream;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import net.sf.jasperreports.engine.JRDataSource;
import net.sf.jasperreports.engine.JasperFillManager;
import net.sf.jasperreports.engine.JasperPrint;
import net.sf.jasperreports.engine.JasperReport;
import net.sf.jasperreports.jakarta.servlets.BaseHttpServlet;

/**
 * Handles HTTP requests for this Skyve web endpoint.
 *
 * <p>Servlet API override parameters are intentionally left unannotated because
 * {@link HttpServlet} does not declare nullness constraints for them.
 */
@SuppressWarnings("java:S1192") // Repeated literals are deliberate report response header/script fragments.
public class ReportServlet extends HttpServlet {
    private static final Logger HTTP_LOGGER = Category.HTTP.logger();

	private static final long serialVersionUID = 1L;

	public static final String REPORT_PATH = "/report";
	public static final String EXPORT_PATH = "/export";

	/**
	 * Handles report POST requests by delegating to the common GET processing path.
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
	public void doPost(@SuppressWarnings("null") @Nonnull HttpServletRequest request, @SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws ServletException, IOException {
		doGet(request, response);
	}

	/**
	 * Dispatches report and export requests inside a persistence context bound to the authenticated user.
	 *
	 * <p>Side effects: starts and commits or rolls back the current persistence conversation, resolves the
	 * current user from the servlet request, and redirects unexpected failures to the shared error page.
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
	public void doGet(@SuppressWarnings("null") @Nonnull HttpServletRequest request, @SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws ServletException, IOException {
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			try {
				persistence.begin();
				Principal userPrincipal = request.getUserPrincipal();
				User user = WebUtil.processUserPrincipalForRequest(request, (userPrincipal == null) ? null : userPrincipal.getName());
				if (user == null) {
					throw new SessionEndedException(request.getLocale());
				}
				persistence.setUser(user);

				String path = request.getServletPath();
				if (REPORT_PATH.equals(path)) {
					doReport(request, response);
				}
				else if (EXPORT_PATH.equals(path)) {
					doExport(request, response);
				}
				else {
					throw new IllegalStateException("Report path " + path + " is unknown.");
				}
			}
			catch (Exception e) {
				persistence.rollback();
				String reference = WebErrorUtil.logUnexpectedAndGetReference(HTTP_LOGGER, "Report servlet request failed", e);
				redirectToErrorPage(response, reference);
			}
		}
		finally {
			persistence.commit(true);
		}
	}

	/**
	 * Redirects an unexpected servlet failure to the standard Skyve error page using the supplied reference.
	 *
	 * <p>Side effects: sends an HTTP redirect when possible, otherwise falls back to writing a minimal HTML
	 * error response directly to the servlet output stream.
	 */
	private static void redirectToErrorPage(@Nonnull HttpServletResponse response, @Nonnull String reference) {
		try {
			String errorURI = WebErrorUtil.appendErrorReference(Util.getSkyveContextUrl() + "/pages/error.jsp", reference);
			response.sendRedirect(response.encodeRedirectURL(errorURI));
		}
		catch (IOException ioe) {
			HTTP_LOGGER.warn("Could not redirect report request failure to error page for reference {}", reference, ioe);
			writeReportError(response, reference);
		}
	}

	/**
	 * Generates or executes a report request and streams the formatted result to the client.
	 *
	 * <p>This method handles both generated edit-view reports and named report definitions, resolves the
	 * driving bean or list model from request context, enforces access checks, and delegates final response
	 * formatting to {@link #pumpOutReportFormat(byte[], JasperPrint, ReportFormat, String, HttpSession, HttpServletResponse)}.
	 *
	 * <p>Side effects: reads request parameters, may restore conversation state, may load persistent beans,
	 * executes JasperReports rendering, and writes either report bytes or a generic HTML error response.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static void doReport(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response) {
		try {
			String moduleName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.MODULE_NAME)));
			if (moduleName == null) {
				throw new ServletException("No module name in the URL");
			}
			String documentName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.DOCUMENT_NAME)));
			if (documentName == null) {
				throw new ServletException("No document name in the URL");
			}
			String formatString = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.REPORT_FORMAT)));
			if (formatString == null) {
				throw new ServletException("No report format in the URL");
			}
			ReportFormat format = ReportFormat.valueOf(formatString);

			// Report name can be null if this is a print action - the report is generated.
			String reportName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.REPORT_NAME)));

			AbstractPersistence persistence = AbstractPersistence.get();
			User user = persistence.getUser();
			Customer customer = user.getCustomer();
			Module module = customer.getModule(moduleName);
			Document document = module.getDocument(customer, documentName);
			UxUi uxui = UserAgent.getSelection(request).getUxUi();

			// Find the context bean
			// Note - if there is no form in the view then there is no web context
			String contextKey = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.CONTEXT_NAME)));
			AbstractWebContext webContext = StateUtil.getCachedConversation(contextKey, request);
			Bean bean = WebUtil.getConversationBeanFromRequest(webContext, request);
			
			ByteArrayOutputStream baos = new ByteArrayOutputStream();
			final JasperPrint jasperPrint;
			if (reportName == null) { // need to generate the report
				EXT.checkAccess(user, UserAccess.singular(moduleName, documentName), uxui.getName());
				
				reportName = moduleName + " - " + documentName;

				final DesignSpecification designSpecification = new DesignSpecification();
				designSpecification.setName("EditView");
				designSpecification.setModuleName(moduleName);
				designSpecification.setDocumentName(documentName);
				designSpecification.setUxui(uxui.getName());

				final ReportDesignGenerator generator = ReportDesignGeneratorFactory.getGeneratorForDesign(designSpecification);
				generator.populateDesign(designSpecification);
				designSpecification.setMode(DesignSpecification.Mode.bean);
				designSpecification.setDefinitionSource(DesignSpecification.DefinitionSource.view);
				designSpecification.setReportType(DesignSpecification.ReportType.report);

				final JasperReportRenderer reportRenderer = new JasperReportRenderer(designSpecification);

				final Map<String, Object> parameters = getParameters(request);
				parameters.put(JasperReportRenderer.DESIGN_SPEC_PARAMETER_NAME, designSpecification);
				jasperPrint = JasperReportUtil.runReport(reportRenderer.getReport(), user, document, parameters, bean, format, baos);
			}
			else {
				EXT.checkAccess(user, UserAccess.report(moduleName, documentName, reportName), uxui.getName());

				final String isList = request.getParameter(AbstractWebContext.IS_LIST);
				if (isList != null && Boolean.parseBoolean(isList)) {
					final String queryName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.QUERY_NAME)));
					final String modelName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.MODEL_NAME)));
					final String documentOrQueryOrModelName = (modelName != null) ? modelName : ((queryName != null) ? queryName : documentName);
					// Note this method checks user access and read permission.
					final ListModel<Bean> listModel = JasperReportUtil.getQueryListModel(module, documentOrQueryOrModelName, uxui.getName());
					jasperPrint = JasperReportUtil.runReport(user, document, reportName, getParameters(request), listModel, format, baos);
				}
				else {
					// Manually load the bean if an id is specified but there is no appropriate bean to load from the conversation.
					final String id = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.ID_NAME)));
					if ((id != null) && ((bean == null) || ((contextKey != null) && (! contextKey.endsWith(id))))) {
						bean = persistence.retrieve(document, id);
						if (bean == null) {
							throw new NoResultsException();
						}
						if (! user.canReadBean(id, bean.getBizModule(), bean.getBizDocument(), bean.getBizCustomer(), bean.getBizDataGroupId(), bean.getBizUserId())) {
							throw new SecurityException("read this data", user.getName());
						}
					}

					jasperPrint = JasperReportUtil.runReport(user, document, reportName, getParameters(request), bean, format, baos);
				}
			}

			pumpOutReportFormat(baos.toByteArray(), jasperPrint, format, reportName, request.getSession(), response);
		}
		catch (Exception e) {
			String reference = WebErrorUtil.logUnexpectedAndGetReference(HTTP_LOGGER, "Report generation failed", e);
			writeReportError(response, reference);
		}
	}

	/**
	 * Writes a generic HTML error response for a failed report request using the servlet output stream.
	 */
	private static void writeReportError(@Nonnull HttpServletResponse response, @Nonnull String reference) {
		try (ServletOutputStream out = response.getOutputStream()) {
			writeReportError(response, out, reference);
		}
		catch (IOException ioe) {
			HTTP_LOGGER.warn("Could not open report error response stream for reference {}", reference, ioe);
		}
	}

	/**
	 * Writes a generic HTML error response for a failed report request to the supplied output stream.
	 *
	 * <p>Side effects: resets the servlet response when it is still mutable, sets a 500 status, and emits a
	 * minimal UTF-8 HTML payload containing the supplied support reference.
	 */
	private static void writeReportError(@Nonnull HttpServletResponse response, @Nonnull OutputStream out, @Nonnull String reference) {
		writeReportError(response,
							out,
							HttpServletResponse.SC_INTERNAL_SERVER_ERROR,
							"<h3>" + OWASP.escapeHtml(WebErrorUtil.genericMessage(reference)) + "</h3>");
	}

	/**
	 * Writes an HTML error response for a failed report request to the supplied output stream.
	 *
	 * <p>Side effects: resets the servlet response when it is still mutable, sets the status, and emits a
	 * minimal UTF-8 HTML payload containing the supplied markup.
	 */
	private static void writeReportError(@Nonnull HttpServletResponse response,
											@Nonnull OutputStream out,
											int status,
											@Nonnull String markup) {
		try {
			if (response.isCommitted()) {
				HTTP_LOGGER.warn("Could not write report error response {} because the response is already committed.", markup);
				return;
			}
			response.reset();
			response.setStatus(status);
			response.setContentType(MimeType.html.toString());
			response.setCharacterEncoding(StandardCharsets.UTF_8.name());
			out.write(("<html><head/><body>" + markup + "</body></html>").getBytes(StandardCharsets.UTF_8.name()));
			out.flush();
		}
		catch (IOException ioe) {
			HTTP_LOGGER.warn("Could not write report error response {}", markup, ioe);
		}
	}

	/**
	 * Extracts report parameters from the request after excluding servlet control parameters.
	 *
	 * <p>Returned values are sanitised as text because this helper is used for report execution parameters
	 * sourced directly from the HTTP request.
	 */
	private static @Nonnull Map<String, Object> getParameters(@Nonnull HttpServletRequest request) {
//		 TODO coercion somehow...
		Map<String, Object> params = new TreeMap<>();

		for (String paramName : request.getParameterMap().keySet()) {
			String paramValue = request.getParameter(paramName);
			if (! (AbstractWebContext.CONTEXT_NAME.equals(paramName) ||
					AbstractWebContext.ID_NAME.equals(paramName) ||
					AbstractWebContext.REPORT_FORMAT.equals(paramName) ||
					AbstractWebContext.MODULE_NAME.equals(paramName) ||
					AbstractWebContext.DOCUMENT_NAME.equals(paramName) ||
					AbstractWebContext.REPORT_NAME.equals(paramName))) {
				params.put(paramName, OWASP.sanitiseToText(Sanitisation.text, Util.processStringValue(paramValue)));
				if (UtilImpl.HTTP_TRACE) HTTP_LOGGER.info("ReportServlet: Report Parameter {} = {}", paramName, paramValue);
			}
		}

		return params;
	}

	/**
	 * Configures the HTTP response for the selected report format and streams the rendered bytes to the client.
	 *
	 * <p>Side effects: sets content headers, content disposition, cache headers, content length, and for HTML
	 * reports stores the {@link JasperPrint} in the session for JasperReports viewer integration.
	 */
	private static void pumpOutReportFormat(@Nonnull byte[] bytes,
												@Nullable JasperPrint jasperPrint,
												@Nonnull ReportFormat format,
												@Nonnull String fileNameNoSuffix,
												@Nonnull HttpSession session,
												@Nonnull HttpServletResponse response)
	throws IOException {
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());

		StringBuilder sb = new StringBuilder(64);
		switch (format) {
		case txt:
			response.setContentType(MimeType.plain.toString());
			break;
		case csv:
			response.setContentType(MimeType.csv.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".csv")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case html:
			response.setContentType(MimeType.html.toString());
			sb.append("inline; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".html")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
// TODO maybe I should UUEncode this thing to the client
			session.setAttribute(BaseHttpServlet.DEFAULT_JASPER_PRINT_SESSION_ATTRIBUTE, jasperPrint);
			break;
		case pdf:
			response.setContentType(MimeType.pdf.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".pdf")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case xls:
			response.setContentType(MimeType.excel.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".xls")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case rtf:
			response.setContentType(MimeType.rtf.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".rtf")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case odt:
			response.setContentType(MimeType.openDocumentText.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".odt")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case ods:
			response.setContentType(MimeType.openDocumentSpreadsheet.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".ods")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case docx:
			response.setContentType(MimeType.docx.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".docx")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case xlsx:
			response.setContentType(MimeType.xlsx.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".xlsx")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case pptx:
			response.setContentType(MimeType.pptx.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".pptx")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		case xml:
			response.setContentType(MimeType.xml.toString());
			sb.append("attachment; filename=\"").append(OWASP.sanitiseFileName(fileNameNoSuffix + ".xml")).append('"');
			response.setHeader("Content-Disposition", sb.toString());
			break;
		default:
			throw new IllegalStateException("Report format " + format + " not catered for.");
		}

		response.setContentLength(bytes.length);

		// NEED TO KEEP THIS FOR IE TO SHOW PDFs ACTIVE-X temp files required
		response.setHeader("Cache-Control", "cache");
		response.setHeader("Pragma", "cache");
		response.addDateHeader("Expires", System.currentTimeMillis() + (60000)); // 1 minute

		try (ServletOutputStream outputStream = response.getOutputStream()) {
			Util.chunkBytesToOutputStream(bytes, outputStream);
			outputStream.flush();
		}
	}

	/**
	 * Exports list-model data based on SmartClient criteria posted from the web client.
	 *
	 * <p>This method reconstructs the target query or model from the request payload, applies access checks,
	 * rebuilds filter criteria, derives export columns, fills a Jasper report from the resulting iterable, and
	 * streams the generated document back to the client.
	 */
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	private static void doExport(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response)
	throws IOException {
		try (ServletOutputStream out = response.getOutputStream()) {
			AbstractPersistence persistence = AbstractPersistence.get();
			try {
				User user = persistence.getUser();
				Customer customer = user.getCustomer();

				String valuesParam = request.getParameter("values");
				if (UtilImpl.HTTP_TRACE) {
					final String log = OWASP.sanitiseLog(valuesParam);
					HTTP_LOGGER.info(log);
				}
				// A "null" JSON value carries no report parameters either
				@SuppressWarnings("unchecked")
				Map<String, Object> values = (valuesParam == null) ? null : (Map<String, Object>) JSON.unmarshall(user, valuesParam);
				if (values == null) {
					response.setContentType(MimeType.html.toString());
					response.setCharacterEncoding(StandardCharsets.UTF_8.name());
					out.write("<html><head><title>Missing Report Parameters</head><body><h1>There are no report parameters in this request</h1></body></html>".getBytes(StandardCharsets.UTF_8));
					return;
				}
				String module_QueryOrModel = (String) values.get("ds");
				int _Index = module_QueryOrModel.indexOf('_');
				String moduleName = module_QueryOrModel.substring(0, _Index);
				Module module = customer.getModule(moduleName);
				String documentOrQueryOrModelName = module_QueryOrModel.substring(_Index + 1);
				Document drivingDocument = null;
				ListModel<Bean> model = null;
				UxUi uxui = UserAgent.getSelection(request).getUxUi();
				int __Index = documentOrQueryOrModelName.indexOf("__");
				if (__Index >= 0) {
					String documentName = documentOrQueryOrModelName.substring(0, __Index);
					String modelName = documentOrQueryOrModelName.substring(__Index + 2);

					EXT.checkAccess(user, UserAccess.modelAggregate(moduleName, documentName, modelName), uxui.getName());

					Document document = module.getDocument(customer, documentName);
					model = document.getListModel(customer, modelName, true);

					// Set the context bean in the list model
					// Note - if there is no form in the view then there is no web context
					String contextKey = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.CONTEXT_NAME)));
					AbstractWebContext webContext = StateUtil.getCachedConversation(contextKey, request);
					model.setBean(WebUtil.getConversationBeanFromRequest(webContext, request));

					drivingDocument = model.getDrivingDocument();
					if (drivingDocument == null) {
						throw new IllegalStateException("List model " + modelName + " in document " + documentName + " has no driving document");
					}
				}
				else {
					MetaDataQueryDefinition query = module.getMetaDataQuery(documentOrQueryOrModelName);
					if (query == null) {
						EXT.checkAccess(user, UserAccess.documentAggregate(moduleName, documentOrQueryOrModelName), uxui.getName());
						query = module.getDocumentDefaultQuery(customer, documentOrQueryOrModelName);
					}
					else {
						EXT.checkAccess(user, UserAccess.queryAggregate(moduleName, documentOrQueryOrModelName), uxui.getName());
					}
					drivingDocument = query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
					model = EXT.newListModel(query);
				}

				if (! user.canReadDocument(drivingDocument)) {
					throw new SecurityException("read this data", user.getName());
				}

				String tagId = (String) values.get("tagId");
				model.setSelectedTagId(tagId);

				// add filter criteria
				@SuppressWarnings("unchecked")
				Map<String, Object> criteria = (Map<String, Object>) values.get("criteria");
				if (criteria != null) {
					String operator = (String) criteria.get("operator");
					if (operator != null) { // advanced criteria
						@SuppressWarnings("unchecked")
						List<Map<String, Object>> advancedCriteria = (List<Map<String, Object>>) criteria.get("criteria");
						CompoundFilterOperator compoundOperator = CompoundFilterOperator.valueOf(operator);
						SmartClientListServlet.refuseUnsupportedCriteria(customer, module, drivingDocument, compoundOperator, advancedCriteria);
						SmartClientListServlet.addAdvancedFilterCriteriaToQuery(module,
																					drivingDocument,
																					user,
																					compoundOperator,
																					advancedCriteria,
																					tagId,
																					model);
					}
					else { // simple criteria
						SmartClientListServlet.addSimpleFilterCriteriaToQuery(module,
																				drivingDocument,
																				customer,
																				SmartClientFilterOperator.substring,
																				criteria,
																				tagId,
																				model);
					}
				}

				JasperPrint jasperPrint = null;

				try (AutoClosingIterable<Bean> iterable = model.iterate()) {
					JRDataSource dataSource = new SkyveDataSource(user, iterable.iterator());

					ReportDesignParameters designParams = new ReportDesignParameters();
					designParams.setReportFormat(ReportFormat.valueOf((String) values.get("reportFormat")));
					designParams.setReportStyle(ReportStyle.valueOf((String) values.get("style")));

					designParams.setPageWidth(((Number) values.get("width")).intValue());
					designParams.setPageHeight(((Number) values.get("height")).intValue());
					designParams.setPaginated(Boolean.TRUE.equals(values.get("isPaginated")));
					designParams.setPretty(Boolean.TRUE.equals(values.get("isPretty")));
					designParams.setShowSummary(Boolean.TRUE.equals(values.get("showSummary")));

					applyMargins(designParams, values);

					@SuppressWarnings("unchecked")
					List<Map<String, Object>> columns = (List<Map<String, Object>>) values.get("columns");
					for (Map<String, Object> column : columns) {
						ReportColumn reportColumn = new ReportColumn();
						String name = (String) column.get("name");
						// Check for column projection injection - ie the column name supplied
						// 1. has no name, 2. is not part of the given model, is not a projected column in the model
						if (name == null) {
							throw new SecurityException("Malformed report columns", user.getName());
						}
						String binding = name.replace('_', '.');
						if (! PersistentBean.FLAG_COMMENT_NAME.equals(binding)) { // allow bizFlagComment
							MetaDataQueryColumn mdqc = model.getColumns().stream()
																.filter(c -> binding.equals(c.getBinding()) || binding.equals(c.getName()))
																.findAny().orElse(null);
							if (mdqc == null) {
								throw new SecurityException("Non-existent data", user.getName());
							}
							if ((mdqc instanceof MetaDataQueryProjectedColumn projectedColumn) &&
									(! projectedColumn.isProjected())) {
								throw new SecurityException("Non-projected data", user.getName());
							}
						}
						reportColumn.setName(binding);
						reportColumn.setLine(((Number) column.get("line")).intValue());
						reportColumn.setTitle((String) column.get("title"));
						reportColumn.setWidth(((Number) column.get("width")).intValue());
						String align = (String) column.get("align");
						if (align != null) {
							reportColumn.setAlignment(ColumnAlignment.valueOf(align));
						}
						else {
							reportColumn.setAlignment(ColumnAlignment.left);
						}
						if (reportColumn.getName() != null) {
							final Attribute attribute = drivingDocument.getPolymorphicAttribute(customer, binding);
							if (attribute != null) {
								reportColumn.setAttributeType(attribute.getAttributeType());
								if (attribute instanceof ConvertibleField convertibleField) {
									Converter<?> converter = convertibleField.getConverterForCustomer(customer);
									if (converter != null) {
										reportColumn.setFormatPattern(converter.getFormatPattern());
									}
								}
							}
						}

						designParams.getColumns().add(reportColumn);
					}

					final JasperReportRenderer reportRenderer = new JasperReportRenderer(designParams);
					JasperReport jasperReport = reportRenderer.getReport();

					Map<String, Object> params = new TreeMap<>();
					StringBuilder sb = new StringBuilder(256);
					sb.append(UtilImpl.getAbsoluteBasePath()).append(ProvidedRepository.CUSTOMERS_NAMESPACE);
					sb.append(customer.getName()).append('/').append(ProvidedRepository.RESOURCES_NAMESPACE);
					params.put("RESOURCE_DIR", sb.toString());
					params.put("TITLE", model.getLocalisedDescription());

					jasperPrint = JasperFillManager.fillReport(jasperReport, params, dataSource);
				}

				ByteArrayOutputStream baos = new ByteArrayOutputStream();
				ReportFormat format = ReportFormat.valueOf((String) values.get("reportFormat"));
				JasperReportUtil.runReport(jasperPrint, format, baos);

				pumpOutReportFormat(baos.toByteArray(),
									jasperPrint,
									format,
									(String) values.get("fileNameNoSuffix"),
									request.getSession(),
									response);
			}
			catch (ValidationException e) {
				WebErrorUtil.logFailureAndGetReference(HTTP_LOGGER, "Report export failed", e);
				StringBuilder message = new StringBuilder(128);
				for (Message m : e.getMessages()) {
					message.append("<h3>").append(OWASP.sanitiseMessage(m.getText())).append("</h3>");
				}
				writeReportError(response, out, HttpServletResponse.SC_BAD_REQUEST, message.toString());
			}
			catch (Exception e) {
				String reference = WebErrorUtil.logUnexpectedAndGetReference(HTTP_LOGGER, "Report export failed", e);
				writeReportError(response, out, reference);
			}
		}
	}

	/**
	 * Sets the page margins of an export from the export dialog's values.
	 *
	 * @param designParams the export design to set
	 * @param values the export dialog values, with numeric "top", "left", "bottom" and "right" entries
	 */
	static void applyMargins(@Nonnull ReportDesignParameters designParams, @Nonnull Map<String, Object> values) {
		designParams.setTopMargin(((Number) values.get("top")).intValue());
		designParams.setLeftMargin(((Number) values.get("left")).intValue());
		designParams.setBottomMargin(((Number) values.get("bottom")).intValue());
		designParams.setRightMargin(((Number) values.get("right")).intValue());
	}
}
