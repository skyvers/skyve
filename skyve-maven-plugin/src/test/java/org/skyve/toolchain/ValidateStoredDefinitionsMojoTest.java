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
import java.util.stream.Stream;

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
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.springframework.test.util.ReflectionTestUtils;

/**
 * Tests the {@code validateStoredDefinitions} goal's handling of its parameters and results, over a repository whose
 * customer has no modules, and the goal itself over a small project's metadata read by a real repository (a customer
 * with one module and document): it passes a valid export and fails the build on one naming a removed binding. The
 * validation's rules are tested against the full metadata in skyve-war ({@code StoredDefinitionFilesH2Test}).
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

	/**
	 * The goal, over a project's metadata read by a real repository, passes an export whose task validates and fails
	 * the build on one whose task sets a binding the document no longer has, naming its file and the step (checklist
	 * item 13).
	 */
	@Test
	void validatesAnExportAgainstTheProjectsMetadata() throws Exception {
		Path project = project();
		Path valid = export("valid", "reference");
		Path broken = export("broken", "removed");

		ProjectMojo passing = new ProjectMojo(valid, project, tempDir);
		ProjectMojo failing = new ProjectMojo(broken, project, tempDir);

		// the metadata's schemas load once per JVM from the base path, as for NewDocumentMojoTest; and the goal's JVM has
		// no persistence, which another goal's test (FlutterInitMojoTest) leaves set
		Object basePath = ReflectionTestUtils.getField(UtilImpl.class, "absoluteBasePath");
		Class<? extends AbstractPersistence> persistence = AbstractPersistence.IMPLEMENTATION_CLASS;
		ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", project.toString() + '/');
		AbstractPersistence.IMPLEMENTATION_CLASS = null;
		String message;
		try {
			assertDoesNotThrow(passing::execute);
			message = assertThrows(MojoFailureException.class, failing::execute).getMessage();
		}
		finally {
			ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", basePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = persistence;
		}
		assertTrue(message.startsWith("1 problem(s) in the stored definitions of " + broken +
										", the first: demo/saved/owner/modules/shop/tasks/MakeItem.xml: steps[1].set@binding (binding): "),
					message);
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
	 * Writes a project's metadata: the schemas (copied from skyve-war's), and customer {@code demo} with module
	 * {@code shop}, whose document {@code Item} has one attribute, {@code reference}, on its edit view, and whose role
	 * {@code clerk} may create items.
	 *
	 * @return the project's folder, the repository's base
	 */
	private Path project() throws Exception {
		Path project = Files.createDirectories(tempDir.resolve("project"));
		Path schemas = Files.createDirectories(project.resolve("schemas"));
		Path source = Path.of(System.getProperty("user.dir")).resolveSibling("skyve-war/src/main/java/schemas");
		try (Stream<Path> files = Files.list(source)) {
			for (Path schema : files.toList()) {
				Files.copy(schema, schemas.resolve(schema.getFileName()));
			}
		}
		Path customer = Files.createDirectories(project.resolve("customers/demo"));
		Files.writeString(customer.resolve("demo.xml"), """
				<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
				<customer name="demo" xmlns="http://www.skyve.org/xml/customer" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
					<defaultDateConverter>DD_MMM_YYYY</defaultDateConverter>
					<defaultTimeConverter>HH24_MI</defaultTimeConverter>
					<defaultDateTimeConverter>DD_MMM_YYYY_HH24_MI</defaultDateTimeConverter>
					<defaultTimestampConverter>DD_MMM_YYYY_HH24_MI_SS</defaultTimestampConverter>
					<modules homeModule="shop">
						<module name="shop" />
					</modules>
				</customer>
				""");
		Path module = Files.createDirectories(project.resolve("modules/shop"));
		Files.writeString(module.resolve("shop.xml"), """
				<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
				<module name="shop" title="Shop" xmlns="http://www.skyve.org/xml/module" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
					<homeRef>edit</homeRef>
					<homeDocument>Item</homeDocument>
					<documents>
						<document ref="Item" />
					</documents>
					<roles>
						<role name="clerk">
							<description>Makes items.</description>
							<privileges>
								<document name="Item" permission="CRUDC" />
							</privileges>
						</role>
					</roles>
					<menu>
						<edit name="Item" document="Item">
							<role name="clerk" />
						</edit>
					</menu>
				</module>
				""");
		Path document = Files.createDirectories(module.resolve("Item"));
		Files.writeString(document.resolve("Item.xml"), """
				<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
				<document name="Item" xmlns="http://www.skyve.org/xml/document" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
					<persistent name="SHP_Item" />
					<singularAlias>Item</singularAlias>
					<pluralAlias>Items</pluralAlias>
					<bizKey expression="{reference}" />
					<attributes>
						<text name="reference">
							<displayName>Reference</displayName>
							<length>50</length>
						</text>
					</attributes>
				</document>
				""");
		// a view of its own, as a project's document has, so none is scaffolded (which reads the user's locale)
		Path views = Files.createDirectories(document.resolve("views"));
		Files.writeString(views.resolve("edit.xml"), """
				<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
				<view name="edit" title="Item" xmlns="http://www.skyve.org/xml/view" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
					<form>
						<column />
						<row><item><textField binding="reference" /></item></row>
					</form>
					<actions><defaults /></actions>
				</view>
				""");
		return project;
	}

	/**
	 * Writes an export of customer {@code demo} holding one saved task, which makes an item and sets a binding.
	 *
	 * @param name the export's folder
	 * @param binding the binding the task sets
	 * @return the export's folder
	 */
	private Path export(String name, String binding) throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve(name + "/demo/saved/owner/modules/shop/tasks"));
		Files.writeString(tasks.resolve("MakeItem.xml"),
							"<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"MakeItem\" effect=\"creates\">" +
								"<description>Makes an item.</description><steps><new document=\"Item\" />" +
								"<set binding=\"" + binding + "\" expression=\"R-1\" /><save /></steps></task>");
		return tempDir.resolve(name);
	}

	/**
	 * The goal with its parameters set as Maven sets them, over a project's metadata read by a real repository at the
	 * project's folder (the seam gives its base).
	 */
	private static final class ProjectMojo extends ValidateStoredDefinitionsMojo {
		/** The project's folder, whose metadata the repository reads. */
		private final Path metadata;

		private ProjectMojo(Path storedDefinitions, Path metadata, Path testClasspath) throws DependencyResolutionRequiredException {
			this.metadata = metadata;
			MavenProject mavenProject = mock(MavenProject.class);
			when(mavenProject.getTestClasspathElements()).thenReturn(List.of(testClasspath.toString()));
			ReflectionTestUtils.setField(this, "project", mavenProject);
			ReflectionTestUtils.setField(this, "srcDir", "src/main/java/");
			ReflectionTestUtils.setField(this, "storedDefinitions", storedDefinitions.toFile());
			ReflectionTestUtils.setField(this, "customer", "demo");
		}

		@Override
		ProvidedRepository newRepository() {
			return new LocalDesignRepository(metadata.toString());
		}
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
