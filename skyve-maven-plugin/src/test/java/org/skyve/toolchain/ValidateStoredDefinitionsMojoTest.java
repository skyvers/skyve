package org.skyve.toolchain;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.File;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.apache.maven.artifact.DependencyResolutionRequiredException;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.project.MavenProject;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.springframework.test.util.ReflectionTestUtils;

/**
 * Tests the {@code validateStoredDefinitions} goal's handling of its parameters and results, over a repository whose
 * customer has no modules and without the metadata's schemas, so no definition is parsed here: the validation itself
 * is tested against real metadata in skyve-war ({@code StoredDefinitionFilesH2Test}).
 */
class ValidateStoredDefinitionsMojoTest {
	@TempDir
	Path tempDir;

	/** The context class loader before a test, which the goal's classpath replaces. */
	private ClassLoader contextClassLoader;

	@BeforeEach
	void rememberClassLoader() {
		contextClassLoader = Thread.currentThread().getContextClassLoader();
	}

	@AfterEach
	void clearRepository() {
		ProvidedRepositoryFactory.set(null);
		Thread.currentThread().setContextClassLoader(contextClassLoader);
	}

	@Test
	@SuppressWarnings("static-method")
	void refusesWithoutTheDefinitions() {
		String message = assertThrows(MojoExecutionException.class, () -> new ValidateStoredDefinitionsMojo().execute()).getMessage();
		assertTrue(message.contains("-DstoredDefinitions"), message);
	}

	/**
	 * A customer the project does not have is refused, once the goal has put the project's test classpath and source
	 * directory on the context class loader, as Maven's project gives them.
	 */
	@Test
	void refusesACustomerThatDoesNotExist() throws Exception {
		Path classes = Files.createDirectories(tempDir.resolve("classes"));
		TestMojo mojo = new TestMojo(tempDir.resolve("export"), "nobody", classes);
		MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
		ClassLoader loader = Thread.currentThread().getContextClassLoader();
		List<URL> urls = (loader instanceof URLClassLoader urlLoader) ? List.of(urlLoader.getURLs()) : List.of();
		assertAll(() -> assertEquals("Customer nobody does not exist", e.getMessage()),
					() -> assertEquals(List.of(classes.toUri().toURL(), new File("src/main/java/").toURI().toURL()), urls));
	}

	/**
	 * The goal reads the project's metadata as generateDomain does: a local design repository at the application's base
	 * path (here a project folder with no modules).
	 */
	@Test
	void readsTheProjectsMetadataAtItsBasePath() {
		String jarDirectory = UtilImpl.APPS_JAR_DIRECTORY;
		Object basePath = ReflectionTestUtils.getField(UtilImpl.class, "absoluteBasePath");
		UtilImpl.APPS_JAR_DIRECTORY = tempDir.toString() + '/';
		ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", null);
		try {
			assertInstanceOf(LocalDesignRepository.class, new ValidateStoredDefinitionsMojo().newRepository());
		}
		finally {
			UtilImpl.APPS_JAR_DIRECTORY = jarDirectory;
			ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", basePath);
		}
	}

	@Test
	void passesAnEmptyExport() throws Exception {
		TestMojo mojo = new TestMojo(tempDir, "demo", tempDir);
		assertDoesNotThrow(mojo::execute);
	}

	@Test
	void failsTheBuildOnADefinitionThatDoesNotValidate() throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve("other/system/modules/gone/tasks"));
		Files.writeString(tasks.resolve("Listing.xml"), "<task/>");
		TestMojo mojo = new TestMojo(tempDir, "demo", tempDir);
		MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
		assertEquals("1 problem(s) in the stored definitions of " + tempDir +
						", the first: other/system/modules/gone/tasks/Listing.xml: is of customer other, not demo",
						e.getMessage());
	}

	@Test
	void wrapsAFileThatIsNotWhereAnExportPutsOne() throws Exception {
		Files.writeString(tempDir.resolve("Listing.xml"), "<task/>");
		TestMojo mojo = new TestMojo(tempDir, "demo", tempDir);
		MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
		assertEquals("Failed to validate the stored definitions of " + tempDir, e.getMessage());
		assertInstanceOf(IllegalArgumentException.class, e.getCause());
	}

	/**
	 * The goal with its parameters set as Maven sets them (the project's test classpath one folder), over a customer
	 * {@code demo} with no modules: the repository is the one seam, as a real one needs the metadata's schemas, which
	 * {@code XMLMetaData} loads once per JVM from the base path it first sees (D32).
	 */
	private static final class TestMojo extends ValidateStoredDefinitionsMojo {
		private TestMojo(Path storedDefinitions, String customerName, Path testClasspath) throws DependencyResolutionRequiredException {
			MavenProject mavenProject = mock(MavenProject.class);
			when(mavenProject.getTestClasspathElements()).thenReturn(List.of(testClasspath.toString()));
			ReflectionTestUtils.setField(this, "project", mavenProject);
			ReflectionTestUtils.setField(this, "srcDir", "src/main/java/");
			ReflectionTestUtils.setField(this, "storedDefinitions", storedDefinitions.toFile());
			ReflectionTestUtils.setField(this, "customer", customerName);
		}

		@Override
		ProvidedRepository newRepository() {
			Customer demo = mock(Customer.class);
			when(demo.getName()).thenReturn("demo");
			when(demo.getModules()).thenReturn(List.of());
			ProvidedRepository result = mock(ProvidedRepository.class);
			when(result.getCustomer("demo")).thenReturn(demo);
			return result;
		}
	}
}
