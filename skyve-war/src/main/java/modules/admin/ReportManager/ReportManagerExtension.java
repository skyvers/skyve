package modules.admin.ReportManager;

import java.io.File;
import java.io.FileOutputStream;
import java.io.OutputStream;
import java.nio.charset.Charset;

import org.skyve.CORE;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.ValidationException;
import org.skyve.util.FileUtil;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;

import jakarta.inject.Inject;
import modules.admin.domain.ReportManager;
import modules.admin.domain.ReportTemplate;

/**
 * Extends report manager state with JSON marshalling helpers used by export actions.
 */
public class ReportManagerExtension extends ReportManager {
	private static final long serialVersionUID = 4946402450868738555L;

	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient ReportManagerService reportManagerService;

	/**
	 * Writes a report template JSON specification to the temporary export directory.
	 *
	 * @param report the report template to serialise
	 * @param name the output file stem
	 */
	public void marshallReportBean(final ReportTemplate report, final String name) {
		// marshall each report to a JSON string
		String json = JSON.marshall(CORE.getCustomer(), report);
		byte[] jsonBytes = json.toString().getBytes(Charset.forName("UTF-8"));

		// save the json string to a file
		StringBuilder reportFileName = new StringBuilder(getPathToZip());
		reportFileName.append(File.separator)
				.append(FileUtil.safeFileName(name))
				.append(".")
				.append(MimeType.json.getStandardFileSuffix());

		File targetFile = new File(reportFileName.toString());
		try (OutputStream outStream = new FileOutputStream(targetFile)) {

			outStream.write(jsonBytes);

		} catch (Exception e) {
			LOGGER.error(e.getMessage(), e);
			reportManagerService.cleanUpTemporaryFiles();
			throw new ValidationException(String.format("The report %s could not be written.", OWASP.escapeHtml(name)));
		}
	}
}
