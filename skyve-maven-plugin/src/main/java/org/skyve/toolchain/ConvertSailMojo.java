package org.skyve.toolchain;

import java.io.File;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugins.annotations.Execute;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.sail.engine.ConvertSail;
import org.skyve.sail.engine.ConvertSail.Summary;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;

/**
 * Converts a project's SAIL scripts to agent task drafts, without a running Skyve, as {@link ConvertSail}'s command line
 * does: each script's parts become task drafts, beside a report of what became of each step and whether each draft
 * with nothing left to resolve validates as a saved task (decision 181).
 *
 * <p>The scripts are suites, scripts or folders of scripts; each script's drafts and report go to a folder of its own
 * under the output folder. A missing or unparsable script fails the build with its reason (the file and the line),
 * before anything is written; a draft that does not validate is reported, not failed, as converting is a step towards
 * a task, not a check of one.
 *
 * <p>For example: {@code mvn skyve:convertSail -DsailScripts=src/test/sail/kitchensink.suite.xml -Dcustomer=acme}.
 * The goal compiles the project first, as the conversion reads its actions.
 */
@Mojo(name = "convertSail", requiresDependencyResolution = ResolutionScope.TEST)
@Execute(phase = LifecyclePhase.COMPILE)
public class ConvertSailMojo extends AbstractSkyveMojo {
	private static final Logger LOGGER = LoggerFactory.getLogger(ConvertSailMojo.class);

	/**
	 * Relative source directory.
	 */
	@Parameter(required = true, defaultValue = "src/main/java/")
	private String srcDir;

	/**
	 * The SAIL suites, scripts or folders of scripts to convert, separated by commas on the command line.
	 */
	@Parameter(property = "sailScripts")
	private List<File> sailScripts;

	/**
	 * The folder the drafts and reports are written to, made if it does not exist; a file already there of a name the
	 * conversion writes is replaced, and nothing else is removed.
	 */
	@Parameter(property = "taskDrafts", defaultValue = "${project.build.directory}/task-drafts")
	private File taskDrafts;

	/**
	 * The customer whose metadata the scripts are converted against; the project's only customer when not set.
	 */
	@Parameter(property = "customer")
	private String customer;

	/**
	 * The project's {@code Customisations} class, when it registers expression methods, as for {@code generateDomain}.
	 */
	@Parameter(property = "customisationsClass")
	private String customisationsClass;

	/**
	 * Reads and converts the SAIL scripts, and logs what was written.
	 *
	 * @throws MojoExecutionException when the scripts or the customer are not named, the customer does not exist, or the
	 * 			conversion cannot run: a Skyve persistence is bound to the thread (an earlier goal of the build, such as
	 * 			{@code systemDocumentation}, can leave one), Skyve cannot boot, or a draft or report cannot be written
	 * 			(leaving what was written before it)
	 * @throws MojoFailureException when a script is missing or does not parse, would write outside the output folder, or
	 * 			two would write to one folder, with the reason
	 */
	@Override
	public void execute() throws MojoExecutionException, MojoFailureException {
		if ((sailScripts == null) || sailScripts.isEmpty()) {
			throw new MojoExecutionException("Name the SAIL suites, scripts or folders to convert: -DsailScripts=<suite, script or folder>[,...]");
		}
		Path output = taskDrafts.toPath();
		try {
			configureClasspath(srcDir);
			DomainGenerator.registerCustomisations(customisationsClass);
			ProvidedRepositoryFactory.set(newRepository());
			String customerName = getDefaultOrPromptCustomer(customer);
			if (customerName == null) {
				throw new MojoExecutionException("Name the customer whose metadata the scripts are converted against: -Dcustomer=<customer>");
			}
			Customer c = ProvidedRepositoryFactory.getNullSafe().getCustomer(customerName);
			if (c == null) {
				throw new MojoExecutionException("Customer " + customerName + " does not exist");
			}
			List<Path> paths = new ArrayList<>(sailScripts.size());
			for (File script : sailScripts) {
				paths.add(script.toPath());
			}
			Summary summary = ConvertSail.convert(c, paths, output);
			if (LOGGER.isInfoEnabled()) {
				LOGGER.info(summary.text(output));
			}
		}
		catch (MojoExecutionException e) {
			throw e;
		}
		catch (IllegalArgumentException e) {
			throw new MojoFailureException(e.getMessage(), e);
		}
		catch (Exception e) {
			throw new MojoExecutionException("Failed to convert the SAIL scripts " + sailScripts, e);
		}
	}

	/**
	 * Returns the repository of the project's metadata, as {@code generateDomain} reads it: from the compiled classpath.
	 * A test overrides it, as {@code ValidateStoredDefinitionsMojo}'s does: a real repository reads a project's customer
	 * and modules through {@code XMLMetaData}, whose schemas load once per JVM from the first base path it sees, and the
	 * plugin's tests share one JVM with no project's metadata or schemas.
	 *
	 * @return the repository
	 */
	@SuppressWarnings("static-method") // test seam
	@Nonnull ProvidedRepository newRepository() {
		return new LocalDesignRepository();
	}
}
