package org.skyve.impl.job;

import java.util.ArrayList;
import java.util.List;

import org.quartz.Job;
import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.repository.ProvidedRepository;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nullable;

/**
 * This job visits all the metadata for each customer after app deployment.
 * This job is executed only if access control is on so that the metadata is loaded and ready.
 * 
 * <p>Every customer is validated, each as {@code generateDomain} validates it (its tasks and behaviour action files
 * included), even when an earlier one fails, so that one customer's problems do not hide another's; the job then fails
 * once, naming every customer that failed with its problems. As before, a failure is the job's: the server is already
 * up, and Quartz logs it.
 * 
 * @author mike
 */
public class ValidateMetaDataJob implements Job {

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(ValidateMetaDataJob.class);

	/**
	 * Validates every customer's metadata.
	 *
	 * @param context the job's context; unused
	 * @throws JobExecutionException if there is no repository, or naming every customer whose metadata is not valid,
	 * 			with the first failure as its cause and the others suppressed by it
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context)
	throws JobExecutionException {
		LOGGER.info("Validate metadata");
		List<String> customerNames;
		try {
			ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
			customerNames = repository.getAllCustomerNames();
		}
		catch (Exception e) {
			throw new JobExecutionException("Error encountered whilst validating metadata", e);
		}
		List<String> failures = new ArrayList<>();
		Exception cause = null;
		for (String customerName : customerNames) {
			try {
				DomainGenerator.validate(customerName);
			}
			catch (Exception e) {
				String message = e.getMessage();
				failures.add(customerName + ": " + ((message == null) ? e.getClass().getName() : message));
				if (cause == null) {
					cause = e;
				}
				else {
					cause.addSuppressed(e);
				}
			}
		}
		if (cause != null) {
			throw new JobExecutionException("Error encountered whilst validating metadata of " + failures.size() + " customer(s):\n" +
												String.join("\n", failures),
												cause);
		}
		LOGGER.info("Successfully validated metadata");
	}
}
