package modules.admin.ReportManager.actions;

import java.io.File;

import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.Download;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.util.BeanValidator;
import org.skyve.util.FileUtil;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.inject.Inject;
import modules.admin.ReportManager.ReportManagerExtension;
import modules.admin.ReportManager.ReportManagerService;
import modules.admin.ReportManager.ReportManagerUtil;
import modules.admin.domain.ReportTemplate;

/**
 * Download the report specification as JSON
 * 
 * @author RBB
 *
 */
public class ExportReportSpecifications extends DownloadAction<ReportManagerExtension> {
	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient ReportManagerService reportManagerService;

	/**
	 * Prepare the zip for download
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @throws Exception if the operation fails
	 */
	@Override
	public void prepare(ReportManagerExtension bean, WebContext webContext) throws Exception {
		if (bean.getCurrentReports().size() == 0) {
			throw new ValidationException(new Message("Please select at least one report to export"));
		}

		// validate all reports first
		validateReports(bean);

		File outdir = reportManagerService.getTemporaryPreparationFolder();
		bean.setPathToZip(outdir.getAbsolutePath());

		// write each ReportTemplate to a file within the folder
		for (ReportTemplate report : bean.getCurrentReports()) {
			bean.marshallReportBean(report, report.getName());
		}

	}

	/**
	 * Checks that all reports pass validation before exporting
	 * 
	 * @param bean The ReportManager with all the selected reports to validate
	 * @throws ValidationException if any reports fail validation
	 */
	private static void validateReports(ReportManagerExtension bean) throws ValidationException {
		ValidationException e = new ValidationException();

		for (ReportTemplate report : bean.getCurrentReports()) {
			try {
				BeanValidator.validateBeanAgainstDocument(report);
				BeanValidator.validateBeanAgainstBizlet(report);
			} catch (@SuppressWarnings("unused") ValidationException veT) {
				e.getMessages()
						.add(new Message(
								"The report " + OWASP.escapeHtml(report.getName()) + " is not valid - ensure the report is valid before exporting"));
			}
		}

		if (e.getMessages().size() > 0) {
			throw e;
		}
	}

	/**
	 * Marshall a json version of each report
	 * Save to a temporary folder and then zip and provide as a download
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @return the result
	 * @throws Exception if the operation fails
	 */
	@Override
	public Download download(ReportManagerExtension bean, WebContext webContext) throws Exception {
		Download download = FileUtil.prepareZipDownload(bean.getPathToZip(), ReportManagerUtil.getZipName());

		reportManagerService.cleanUpTemporaryFiles();

		return download;
	}
}
