package org.skyve.toolchain;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.junit.jupiter.api.AfterEach;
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

	@AfterEach
	@SuppressWarnings("static-method")
	void clearRepository() {
		ProvidedRepositoryFactory.set(null);
	}

	@Test
	@SuppressWarnings("static-method")
	void refusesWithoutTheDefinitions() {
		MojoExecutionException e = assertThrows(MojoExecutionException.class, () -> new ValidateStoredDefinitionsMojo().execute());
		assertTrue(e.getMessage().contains("-DstoredDefinitions"), e.getMessage());
	}

	@Test
	void refusesACustomerThatDoesNotExist() {
		TestMojo mojo = new TestMojo(tempDir, "nobody");
		MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
		assertEquals("Customer nobody does not exist", e.getMessage());
		assertEquals("src/main/java/", mojo.classpathSourceDirectory);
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
	void passesAnEmptyExport() {
		TestMojo mojo = new TestMojo(tempDir, "demo");
		assertDoesNotThrow(mojo::execute);
	}

	@Test
	void failsTheBuildOnADefinitionThatDoesNotValidate() throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve("other/system/modules/gone/tasks"));
		Files.writeString(tasks.resolve("Listing.xml"), "<task/>");
		TestMojo mojo = new TestMojo(tempDir, "demo");
		MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
		assertEquals("1 problem(s) in the stored definitions of " + tempDir +
						", the first: other/system/modules/gone/tasks/Listing.xml: is of customer other, not demo",
						e.getMessage());
	}

	@Test
	void wrapsAFileThatIsNotWhereAnExportPutsOne() throws Exception {
		Files.writeString(tempDir.resolve("Listing.xml"), "<task/>");
		TestMojo mojo = new TestMojo(tempDir, "demo");
		MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
		assertEquals("Failed to validate the stored definitions of " + tempDir, e.getMessage());
		assertInstanceOf(IllegalArgumentException.class, e.getCause());
	}

	/**
	 * The goal over a customer {@code demo} with no modules, without the project's classpath.
	 */
	private static final class TestMojo extends ValidateStoredDefinitionsMojo {
		private String classpathSourceDirectory;

		private TestMojo(Path storedDefinitions, String customerName) {
			ReflectionTestUtils.setField(this, "srcDir", "src/main/java/");
			ReflectionTestUtils.setField(this, "storedDefinitions", storedDefinitions.toFile());
			ReflectionTestUtils.setField(this, "customer", customerName);
		}

		@Override
		protected void configureClasspath(String srcDir) {
			classpathSourceDirectory = srcDir;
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
