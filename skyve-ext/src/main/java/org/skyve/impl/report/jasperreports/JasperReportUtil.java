package org.skyve.impl.report.jasperreports;

import java.io.File;
import java.io.OutputStream;
import java.sql.Connection;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.ReportParameters;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.report.ReportFormat;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import net.sf.jasperreports.engine.JRAbstractExporter;
import net.sf.jasperreports.engine.JRDataSource;
import net.sf.jasperreports.engine.JasperFillManager;
import net.sf.jasperreports.engine.JasperPrint;
import net.sf.jasperreports.engine.JasperReport;
import net.sf.jasperreports.engine.export.HtmlExporter;
import net.sf.jasperreports.engine.export.JRCsvExporter;
import net.sf.jasperreports.engine.export.JRExporterContext;
import net.sf.jasperreports.pdf.JRPdfExporter;
import net.sf.jasperreports.engine.export.JRRtfExporter;
import net.sf.jasperreports.engine.export.JRTextExporter;
import net.sf.jasperreports.poi.export.JRXlsExporter;
import net.sf.jasperreports.engine.export.JRXmlExporter;
import net.sf.jasperreports.engine.export.oasis.JROdsExporter;
import net.sf.jasperreports.engine.export.oasis.JROdtExporter;
import net.sf.jasperreports.engine.export.ooxml.JRDocxExporter;
import net.sf.jasperreports.engine.export.ooxml.JRPptxExporter;
import net.sf.jasperreports.engine.export.ooxml.JRXlsxExporter;
import net.sf.jasperreports.engine.util.JRLoader;
import net.sf.jasperreports.export.ExporterConfiguration;
import net.sf.jasperreports.export.ExporterOutput;
import net.sf.jasperreports.export.ReportExportConfiguration;
import net.sf.jasperreports.export.SimpleExporterInput;
import net.sf.jasperreports.export.SimpleHtmlExporterOutput;
import net.sf.jasperreports.export.SimpleOdsReportConfiguration;
import net.sf.jasperreports.export.SimpleOutputStreamExporterOutput;
import net.sf.jasperreports.export.SimpleTextReportConfiguration;
import net.sf.jasperreports.export.SimpleWriterExporterOutput;
import net.sf.jasperreports.export.SimpleXlsReportConfiguration;
import net.sf.jasperreports.export.SimpleXlsxReportConfiguration;
import net.sf.jasperreports.export.SimpleXmlExporterOutput;
import net.sf.jasperreports.web.util.WebHtmlResourceHandler;

/**
 * Utility methods for filling and exporting Jasper reports from Skyve data sources.
 */
public final class JasperReportUtil {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(JasperReportUtil.class);

    private static final String READ_DATA_PERMISSION = "read this data";
	private static final String FILL_REPORT = "FILL REPORT";
	private static final String PUMP_REPORT = "PUMP REPORT";
	private static final String PUMPED_REPORT = "PUMPED REPORT";

	private JasperReportUtil() {
		// disallow instantiation
	}

	/**
	 * Runs a Jasper report using a bean-backed document data source.
	 *
	 * @return The filled report print.
	 */

	public static @Nullable JasperPrint runBeanReport(@Nonnull User user,
															@Nonnull Document document,
															@Nonnull String reportName,
															@Nonnull Map<String, Object> parameters,
															@Nullable Bean bean,
															@Nonnull ReportFormat format,
															@Nonnull OutputStream out)
	throws Exception {
		return runReport(user, document, reportName, parameters, bean, format, out);
	}

	/**
	 * Runs a Jasper report using its SQL query data source.
	 *
	 * @return The filled report print.
	 */

	public static @Nullable JasperPrint runSQLReport(@Nonnull User user,
														@Nonnull Document document,
														@Nonnull String reportName,
														@Nonnull Map<String, Object> parameters,
														@Nonnull ReportFormat format,
														@Nonnull OutputStream out)
	throws Exception {
		// Cast to null to remove method call ambiguity, this does not throw an NPE.
		return runReport(user, document, reportName, parameters, (Bean) null, format, out);
	}

	/**
	 * Loads and runs a Jasper report file for document/bean execution.
	 *
	 * @return The filled report print.
	 */

	public static @Nullable JasperPrint runReport(@Nonnull User user,
														@Nonnull Document document,
														@Nonnull String reportName,
														@Nonnull Map<String, Object> parameters,
														@Nullable Bean bean,
														@Nonnull ReportFormat format,
														@Nonnull OutputStream out)
	throws Exception {
		final Customer customer = user.getCustomer();
		final String reportFileName = preProcess(customer, document, reportName, parameters);
		final JasperReport jasperReport = (JasperReport) JRLoader.loadObject(new File(reportFileName));
		return runReport(jasperReport, user, document, parameters, bean, format, out);
	}

	/**
	 * Loads and runs a Jasper report file for list-model execution.
	 *
	 * @return The filled report print.
	 */

	public static @Nonnull JasperPrint runReport(@Nonnull User user,
													@Nonnull Document document,
													@Nonnull String reportName,
													@Nonnull Map<String, Object> parameters,
													@Nonnull ListModel<Bean> listModel,
													@Nonnull ReportFormat format,
													@Nonnull OutputStream out)
	throws Exception {
		final Customer customer = user.getCustomer();
		final String reportFileName = preProcess(customer, document, reportName, parameters);
		final JasperReport jasperReport = (JasperReport) JRLoader.loadObject(new File(reportFileName));
		return runReport(jasperReport, user, parameters, listModel, format, out);
	}

	/**
	 * Fills and exports a compiled Jasper report using either SQL or document query language.
	 *
	 * @return The filled report print.
	 */

	public static @Nullable JasperPrint runReport(@Nonnull JasperReport jasperReport,
														@Nonnull User user,
														@Nullable Document document,
														@Nonnull Map<String, Object> parameters,
														@Nullable Bean bean,
														@Nonnull ReportFormat format,
														@Nonnull OutputStream out)
	throws Exception {
		String queryLanguage = jasperReport.getQuery().getLanguage();
		LOGGER.info("QUERY LNG = {}", queryLanguage);

		JasperPrint result = null;
		if ("sql".equalsIgnoreCase(queryLanguage)) {
			result = fillSqlReport(jasperReport, parameters, format, out);
		}
		else if ("document".equalsIgnoreCase(queryLanguage)) {
			LOGGER.info(FILL_REPORT);
			Bean reportBean = bean;
			// if we have no bean then see if there is a bizId parameter
			if (reportBean == null) {
				String id = (String) parameters.get(AbstractWebContext.ID_NAME);
				// if we have a bizId then assume its persistent and load it
				if (id != null) {
					reportBean = AbstractPersistence.get().retrieve(document, id);
					if (reportBean == null) {
						throw new NoResultsException();
					}
					if (! user.canReadBean(id, reportBean.getBizModule(), reportBean.getBizDocument(), reportBean.getBizCustomer(), reportBean.getBizDataGroupId(), reportBean.getBizUserId())) {
						throw new SecurityException(READ_DATA_PERMISSION, user.getName());
					}
				}
			}
			result = JasperFillManager.fillReport(jasperReport, parameters, new SkyveDataSource(user, reportBean));
			LOGGER.info(PUMP_REPORT);
			runReport(result, format, out);
			LOGGER.info(PUMPED_REPORT);
		}

		return result;
	}

	/**
	 * Fills and exports a compiled Jasper report from a list-model data source.
	 *
	 * @return The filled report print.
	 */

	public static @Nonnull JasperPrint runReport(@Nonnull JasperReport jasperReport,
													@Nonnull User user,
													@Nonnull Map<String, Object> parameters,
													@Nonnull ListModel<Bean> listModel,
													@Nonnull ReportFormat format,
													@Nonnull OutputStream out)
	throws Exception {
		LOGGER.info(FILL_REPORT);
		JasperPrint result;
		try (AutoClosingIterable<Bean> iterable = listModel.iterate()) {
			final JRDataSource dataSource = new SkyveDataSource(user, iterable.iterator());
			result = JasperFillManager.fillReport(jasperReport, parameters, dataSource);
		}
		LOGGER.info(PUMP_REPORT);
		runReport(result, format, out);
		LOGGER.info(PUMPED_REPORT);

		return result;
	}

	private static @Nonnull JasperPrint fillSqlReport(@Nonnull JasperReport jasperReport,
										@Nonnull Map<String, Object> parameters,
										@Nonnull ReportFormat format,
										@Nonnull OutputStream out)
	throws Exception {
		LOGGER.info(FILL_REPORT);
		JasperPrint result;
		try (Connection connection = EXT.getDataStoreConnection()) {
			result = JasperFillManager.fillReport(jasperReport, parameters, connection);
			LOGGER.info(PUMP_REPORT);
			runReport(result, format, out);
			LOGGER.info(PUMPED_REPORT);
		}
		return result;
	}

	/**
	 * Runs and exports multiple reports described by report parameter descriptors.
	 *
	 * @return The list of filled report prints.
	 */

	@SuppressWarnings("java:S3776") // Complexity OK
	public static @Nonnull List<JasperPrint> runReport(@Nonnull User user,
														@Nonnull List<ReportParameters> reportParameters,
														@Nonnull ReportFormat format,
														@Nonnull OutputStream out)
	throws Exception {
		final Customer customer = user.getCustomer();

		final List<JasperPrint> result = new ArrayList<>();
		for (ReportParameters reportParameter : reportParameters) {
			final String reportFileName = preProcess(customer, reportParameter);
			final JasperReport jasperReport = (JasperReport) JRLoader.loadObject(new File(reportFileName));
			final String queryLanguage = jasperReport.getQuery().getLanguage();

			LOGGER.info("QUERY LNG = {}", queryLanguage);
			if ("sql".equalsIgnoreCase(queryLanguage)) {
				LOGGER.info(FILL_REPORT);
				try (Connection connection = EXT.getDataStoreConnection()) {
					result.add(JasperFillManager.fillReport(jasperReport, reportParameter.getParameters(), connection));
					LOGGER.info(PUMP_REPORT);
					runReport(result, format, out);
					LOGGER.info(PUMPED_REPORT);
				}
			}
			else if ("document".equalsIgnoreCase(queryLanguage)) {
				LOGGER.info(FILL_REPORT);
				Bean reportBean = reportParameter.getBean();
				// if we have no bean then see if there is a bizId parameter
				if (reportBean == null) {
					String id = (String) reportParameter.getParameters().get(AbstractWebContext.ID_NAME);
					// if we have a bizId then assume its persistent and load it
					if (id != null) {
						reportBean = AbstractPersistence.get().retrieve(reportParameter.getDocument(), id);
						if (reportBean == null) {
							throw new NoResultsException();
						}
						if (! user.canReadBean(id, reportBean.getBizModule(), reportBean.getBizDocument(), reportBean.getBizCustomer(), reportBean.getBizDataGroupId(), reportBean.getBizUserId()))
							throw new SecurityException(READ_DATA_PERMISSION, user.getName());
						}
				}
				result.add(JasperFillManager.fillReport(jasperReport,
															reportParameter.getParameters(),
															new SkyveDataSource(user, reportBean)));
			}
		}

		LOGGER.info(PUMP_REPORT);
		runReport(result, format, out);
		LOGGER.info(PUMPED_REPORT);

		return result;
	}

	private static @Nonnull String preProcess(@Nonnull Customer customer, @Nonnull ReportParameters reportParameters) {
		return preProcess(customer, reportParameters.getDocument(), reportParameters.getReportName(), reportParameters.getParameters());
	}

	/**
	 * Adds intrinsic parameters and returns the report file name
	 * 
	 * @param customer
	 * @param document
	 * @param reportName
	 * @param parameters
	 * @return report file name
	 */
	private static @Nonnull String preProcess(@Nonnull Customer customer,
												@Nonnull Document document,
												@Nonnull String reportName,
												@Nonnull Map<String, Object> parameters) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		String result = repository.getReportFileName(customer, document, reportName);
		if (result == null) {
			throw new MetaDataException("Report " + reportName + " in document " + document.getOwningModuleName() + '.' + document.getName() + 
											" for customer " + customer.getName() + " does not exist.");
		}
		StringBuilder sb = new StringBuilder(256);
		sb.append(UtilImpl.getAbsoluteBasePath()).append(ProvidedRepository.CUSTOMERS_NAMESPACE);
		sb.append(customer.getName()).append('/').append(ProvidedRepository.RESOURCES_NAMESPACE);
		parameters.put("RESOURCE_DIR", sb.toString());
		sb.setLength(0);
		sb.append(UtilImpl.getAbsoluteBasePath()).append(ProvidedRepository.MODULES_NAMESPACE);
		sb.append(document.getOwningModuleName()).append('/').append(ProvidedRepository.RESOURCES_NAMESPACE);
		parameters.put("MODULE_RESOURCE_DIR", sb.toString());
		int lastFileSeparator = result.lastIndexOf('/');
		parameters.put("SUBREPORT_DIR", result.substring(0, lastFileSeparator + 1));

		return result;
	}

	/**
	 * Exports a single filled report using the specified format.
	 */

	public static void runReport(@Nonnull JasperPrint jasperPrint,
									@Nonnull ReportFormat format,
									@Nonnull OutputStream out)
	throws Exception {
		final JRAbstractExporter<? extends ReportExportConfiguration, ? extends ExporterConfiguration, ? extends ExporterOutput, ? extends JRExporterContext> exporter = getExporter(format, out);
		exporter.setExporterInput(new SimpleExporterInput(jasperPrint));
		exporter.exportReport();
	}

	/**
	 * Exports multiple filled reports using the specified format.
	 */

	public static void runReport(@Nonnull List<JasperPrint> jasperPrintList, @Nonnull ReportFormat format, @Nonnull OutputStream out)
	throws Exception {
		final JRAbstractExporter<? extends ReportExportConfiguration, ? extends ExporterConfiguration, ? extends ExporterOutput, ? extends JRExporterContext> exporter = getExporter(format, out);
		exporter.setExporterInput(SimpleExporterInput.getInstance(jasperPrintList));
		exporter.exportReport();
	}

	private static @Nonnull JRAbstractExporter<? extends ReportExportConfiguration, ? extends ExporterConfiguration, ? extends ExporterOutput, ? extends JRExporterContext> getExporter(@Nonnull ReportFormat format, @Nonnull OutputStream out) {
		JRAbstractExporter<? extends ReportExportConfiguration, ? extends ExporterConfiguration, ? extends ExporterOutput, ? extends JRExporterContext> result;
		switch (format) {
		case txt:
			SimpleTextReportConfiguration textConfig = new SimpleTextReportConfiguration();
			textConfig.setPageWidthInChars(Integer.valueOf(80));
			textConfig.setPageHeightInChars(Integer.valueOf(24));
			JRTextExporter text = new JRTextExporter();
			text.setConfiguration(textConfig);
			text.setExporterOutput(new SimpleWriterExporterOutput(out));
			result = text;
			break;
		case csv:
			JRCsvExporter csv = new JRCsvExporter();
			csv.setExporterOutput(new SimpleWriterExporterOutput(out));
			result = csv;
			break;
		case html:
			SimpleHtmlExporterOutput htmlOutput = new SimpleHtmlExporterOutput(out);
			htmlOutput.setImageHandler(new WebHtmlResourceHandler("image?image={0}"));
			HtmlExporter html = new HtmlExporter();
			html.setExporterOutput(htmlOutput);
			result = html;
			break;
		case pdf:
			JRPdfExporter pdf = new JRPdfExporter();
			pdf.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = pdf;
			break;
		case xls:
			SimpleXlsReportConfiguration xlsConfig = new SimpleXlsReportConfiguration();
			xlsConfig.setOnePagePerSheet(Boolean.FALSE);
			xlsConfig.setRemoveEmptySpaceBetweenRows(Boolean.TRUE);
			xlsConfig.setRemoveEmptySpaceBetweenColumns(Boolean.TRUE);
			xlsConfig.setUseTimeZone(Boolean.TRUE);
			xlsConfig.setWhitePageBackground(Boolean.FALSE);
			xlsConfig.setDetectCellType(Boolean.TRUE);
			JRXlsExporter xls = new JRXlsExporter();
			xls.setConfiguration(xlsConfig);
			xls.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = xls;
			break;
		case rtf:
			JRRtfExporter rtf = new JRRtfExporter();
			rtf.setExporterOutput(new SimpleWriterExporterOutput(out));
			result = rtf;
			break;
		case odt:
			JROdtExporter odt = new JROdtExporter();
			odt.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = odt;
			break;
		case ods:
			SimpleOdsReportConfiguration odsConfig = new SimpleOdsReportConfiguration();
			odsConfig.setOnePagePerSheet(Boolean.FALSE);
			odsConfig.setRemoveEmptySpaceBetweenRows(Boolean.TRUE);
			odsConfig.setRemoveEmptySpaceBetweenColumns(Boolean.TRUE);
			odsConfig.setUseTimeZone(Boolean.TRUE);
			odsConfig.setWhitePageBackground(Boolean.FALSE);
			odsConfig.setDetectCellType(Boolean.TRUE);
			JROdsExporter ods = new JROdsExporter();
			ods.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = ods;
			break;
		case docx:
			JRDocxExporter docx = new JRDocxExporter();
			docx.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = docx;
			break;
		case xlsx:
			SimpleXlsxReportConfiguration xlsxConfig = new SimpleXlsxReportConfiguration();
			xlsxConfig.setOnePagePerSheet(Boolean.FALSE);
			xlsxConfig.setRemoveEmptySpaceBetweenRows(Boolean.TRUE);
			xlsxConfig.setRemoveEmptySpaceBetweenColumns(Boolean.TRUE);
			xlsxConfig.setUseTimeZone(Boolean.TRUE);
			xlsxConfig.setWhitePageBackground(Boolean.FALSE);
			xlsxConfig.setDetectCellType(Boolean.TRUE);
			JRXlsxExporter xlsx = new JRXlsxExporter();
			xlsx.setConfiguration(xlsxConfig);
			xlsx.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = xlsx;
			break;
		case pptx:
			JRPptxExporter pptx = new JRPptxExporter();
			pptx.setExporterOutput(new SimpleOutputStreamExporterOutput(out));
			result = pptx;
			break;
		case xml:
			JRXmlExporter xml = new JRXmlExporter();
			xml.setExporterOutput(new SimpleXmlExporterOutput(out));
			result = xml;
			break;
		default:
			throw new IllegalStateException("Report format " + format + " not catered for.");
		}

		return result;
	}

	/**
	 * Resolves a list model for a document default query or named metadata query with security checks.
	 *
	 * @param module The module containing the query or document.
	 * @param documentOrQueryName The query name or document name.
	 * @param uxui The UX/UI context identifier used for access checks.
	 * @return A list model for report iteration.
	 */
	public static @Nonnull ListModel<Bean> getQueryListModel(@Nonnull Module module, @Nonnull String documentOrQueryName, @Nonnull String uxui) {
		final String moduleName = module.getName();
		final User user = CORE.getUser();
		final Customer customer = user.getCustomer();
		MetaDataQueryDefinition query = module.getMetaDataQuery(documentOrQueryName);
		if (query == null) {
			EXT.checkAccess(user, UserAccess.documentAggregate(moduleName, documentOrQueryName), uxui);
			query = module.getDocumentDefaultQuery(customer, documentOrQueryName);
		}
		else {
			EXT.checkAccess(user, UserAccess.queryAggregate(moduleName, documentOrQueryName), uxui);
		}

        final Document drivingDocument = query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
		if (! user.canReadDocument(drivingDocument)) {
			throw new SecurityException(READ_DATA_PERMISSION, user.getName());
		}

		return EXT.newListModel(query);
	}
}
