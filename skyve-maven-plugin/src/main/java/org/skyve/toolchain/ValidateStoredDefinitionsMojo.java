package org.skyve.toolchain;

import java.io.File;
import java.util.List;

import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugins.annotations.Execute;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.skyve.impl.agent.StoredDefinitionFiles;
import org.skyve.impl.agent.StoredDefinitionFiles.Definition;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;

/**
 * Validates a site's stored definitions (its saved agent tasks and the administrators' overrides of task files)
 * against the project's metadata, so that a change that breaks one (a removed binding, say) fails the build before
 * the upgrade reaches the site: the build's validation point of decision 12 (R3.4).
 *
 * <p>The definitions are an export ({@code admin}'s Agent Tasks, the Export action: the zip, or the folder it was
 * unzipped into) or a backup zip, whose tables of stored definitions are found from the metadata. Each is validated
 * as its save is ({@code admin.TaskBizlet}), with the rules of its namespace. An export is one customer's, and must be
 * of the customer named; a backup holds every customer's rows, and each is validated against its own customer. A
 * redacted backup is refused.
 *
 * <p>For example: {@code mvn skyve:validateStoredDefinitions -DstoredDefinitions=../acme-tasks.zip -Dcustomer=acme}.
 * The goal compiles the project first, as the validation reads its actions.
 */
@Mojo(name = "validateStoredDefinitions", requiresDependencyResolution = ResolutionScope.TEST)
@Execute(phase = LifecyclePhase.COMPILE)
public class ValidateStoredDefinitionsMojo extends AbstractSkyveMojo {
	private static final Logger LOGGER = LoggerFactory.getLogger(ValidateStoredDefinitionsMojo.class);

	/**
	 * Relative source directory.
	 */
	@Parameter(required = true, defaultValue = "src/main/java/")
	private String srcDir;

	/**
	 * The export (zip or folder) or backup zip to validate.
	 */
	@Parameter(property = "storedDefinitions")
	private File storedDefinitions;

	/**
	 * The customer whose metadata an export's definitions are validated against, and that finds a backup's tables; the
	 * project's only customer when not set.
	 */
	@Parameter(property = "customer")
	private String customer;

	/**
	 * The project's {@code Customisations} class, when it registers expression methods, as for {@code generateDomain}.
	 */
	@Parameter(property = "customisationsClass")
	private String customisationsClass;

	/**
	 * Reads and validates the stored definitions.
	 *
	 * @throws MojoExecutionException when the definitions are not named, the customer does not exist, or the definitions
	 * 			cannot be read
	 * @throws MojoFailureException when a definition does not validate, each problem logged as an error
	 */
	@Override
	public void execute() throws MojoExecutionException, MojoFailureException {
		if (storedDefinitions == null) {
			throw new MojoExecutionException("Name the export or backup to validate: -DstoredDefinitions=<zip or folder>");
		}
		List<String> problems;
		try {
			configureClasspath(srcDir);
			DomainGenerator.registerCustomisations(customisationsClass);
			ProvidedRepositoryFactory.set(newRepository());
			String customerName = getDefaultOrPromptCustomer(customer);
			Customer c = (customerName == null) ? null : ProvidedRepositoryFactory.getNullSafe().getCustomer(customerName);
			if (c == null) {
				throw new MojoExecutionException("Customer " + customerName + " does not exist");
			}
			List<Definition> definitions = StoredDefinitionFiles.read(storedDefinitions.toPath(), c);
			problems = StoredDefinitionFiles.validate(c, definitions);
			LOGGER.info("Validated {} stored definition(s) of {} against customer {} (a backup's rows against their own customers)", Integer.valueOf(definitions.size()), storedDefinitions, customerName);
		}
		catch (MojoExecutionException e) {
			throw e;
		}
		catch (Exception e) {
			throw new MojoExecutionException("Failed to validate the stored definitions of " + storedDefinitions, e);
		}
		if (! problems.isEmpty()) {
			for (String problem : problems) {
				LOGGER.error(problem);
			}
			throw new MojoFailureException(problems.size() + " problem(s) in the stored definitions of " + storedDefinitions + ", the first: " + problems.get(0));
		}
	}

	/**
	 * Returns the repository of the project's metadata, as {@code generateDomain} reads it: from the compiled classpath.
	 * A test overrides it, as {@code SystemDocumentationMojo}'s do: a real repository reads a project's customer and
	 * modules through {@code XMLMetaData}, whose schemas load once per JVM from the first base path it sees, and the
	 * plugin's tests share one JVM with no project's metadata or schemas.
	 *
	 * @return the repository
	 */
	@SuppressWarnings("static-method") // test seam
	@Nonnull ProvidedRepository newRepository() {
		return new LocalDesignRepository();
	}
}
