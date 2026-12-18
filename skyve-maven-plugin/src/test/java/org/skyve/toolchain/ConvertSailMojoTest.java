package org.skyve.toolchain;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeFalse;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.File;
import java.io.UncheckedIOException;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.stream.Stream;

import org.apache.maven.artifact.DependencyResolutionRequiredException;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.project.MavenProject;
import org.codehaus.plexus.components.interactivity.Prompter;
import org.jboss.weld.environment.se.Weld;
import org.jboss.weld.environment.se.WeldContainer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.impl.cdi.SkyveCDIProducer;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.springframework.test.util.ReflectionTestUtils;

/**
 * Tests the {@code convertSail} goal's handling of its parameters and of scripts it cannot convert, over a repository
 * whose customer has no modules: each is refused, or fails the build with its reason, before anything is written. The
 * conversion itself, which boots CDI and Hibernate over the project's generated domain, is tested against the full
 * metadata in skyve-war ({@code ConvertSailH2Test}, the kitchen-sink and converters suites, in this JVM and in one of its
 * own).
 */
class ConvertSailMojoTest {
	@TempDir
	Path tempDir;

	/** The context class loader before a test, which the goal's classpath replaces. */
	private ClassLoader contextClassLoader;

	/**
	 * Remembers the context class loader, which the goal's classpath replaces.
	 */
	@BeforeEach
	void rememberClassLoader() {
		contextClassLoader = Thread.currentThread().getContextClassLoader();
	}

	/**
	 * Clears the repository the goal set and puts the context class loader back.
	 */
	@AfterEach
	void clearRepository() {
		ProvidedRepositoryFactory.set(null);
		Thread.currentThread().setContextClassLoader(contextClassLoader);
	}

	/**
	 * The goal with no scripts named is refused, naming the parameter.
	 */
	@Test
	@SuppressWarnings("static-method")
	void refusesWithoutTheScripts() {
		String message = assertThrows(MojoExecutionException.class, () -> new ConvertSailMojo().execute()).getMessage();
		assertTrue(message.contains("-DsailScripts"), message);
	}

	/**
	 * An empty list of scripts is refused as no scripts are, naming the parameter.
	 */
	@Test
	void refusesAnEmptyListOfScripts() throws Exception {
		TestMojo mojo = new TestMojo(List.of(), "demo");
		String message = assertThrows(MojoExecutionException.class, mojo::execute).getMessage();
		assertTrue(message.contains("-DsailScripts"), message);
	}

	/**
	 * When no customer is named and none is chosen at the prompt (a project with no customer folder, and a prompt that
	 * answers nothing, as in batch mode), the goal is refused naming the parameter, not a customer called null.
	 */
	@Test
	void refusesWithoutACustomer() throws Exception {
		Files.createDirectories(tempDir.resolve("src/customers"));
		TestMojo mojo = new TestMojo(List.of(tempDir.resolve("scripts")), null);
		when(((MavenProject) ReflectionTestUtils.getField(mojo, "project")).getCompileSourceRoots()).thenReturn(List.of(tempDir.resolve("src").toString()));
		ReflectionTestUtils.setField(mojo, "prompter", mock(Prompter.class));
		String message = assertThrows(MojoExecutionException.class, mojo::execute).getMessage();
		assertEquals("Name the customer whose metadata the scripts are converted against: -Dcustomer=<customer>", message);
	}

	/**
	 * CDI starts in the plugin as {@code flutter-init} starts it, discovering the bean archives on the plugin's
	 * classpath: the libraries that convertSail's dependency on skyve-sail would bring, such as OmniFaces, a bean
	 * archive that needs a web request, are excluded from it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void cdiStartsAsFlutterInitStartsIt() {
		Weld weld = new Weld();
		weld.addPackage(true, SkyveCDIProducer.class);
		try (WeldContainer container = weld.initialize()) {
			assertTrue(container.isRunning());
		}
	}

	/**
	 * The browser driver, Faces and its component libraries, and the web tier's security, which skyve-sail and skyve-web
	 * depend on and the converter does not need, are not on the plugin's classpath.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theHarnessAndWebLibrariesAreNotOnThePluginsClasspath() {
		ClassLoader loader = ConvertSailMojoTest.class.getClassLoader();
		List<String> loadable = new ArrayList<>();
		for (String name : List.of("com.codeborne.selenide.Selenide",
									"org.openqa.selenium.WebDriver",
									"com.sun.faces.util.Util",
									"org.primefaces.PrimeFaces",
									"org.omnifaces.util.Faces",
									"org.springframework.security.config.annotation.web.builders.HttpSecurity",
									"org.springframework.security.oauth2.client.registration.ClientRegistration",
									"org.junit.vintage.engine.VintageTestEngine")) {
			try {
				Class.forName(name, false, loader);
				loadable.add(name);
			}
			catch (@SuppressWarnings("unused") ClassNotFoundException e) {
				// not on the classpath, as wanted
			}
		}
		// jars known by their Maven descriptor: PrimeFaces Extensions, the PrimeFaces themes and the Jasper servlets
		for (String descriptor : List.of("META-INF/maven/org.primefaces.extensions/primefaces-extensions/pom.properties",
											"META-INF/maven/org.primefaces.themes/afterdark/pom.properties",
											"META-INF/maven/net.sf.jasperreports/jasperreports-servlets/pom.properties")) {
			if (loader.getResource(descriptor) != null) {
				loadable.add(descriptor);
			}
		}
		assertEquals(List.of(), loadable);
	}

	/**
	 * A customer the project does not have is refused, once the goal has put the project's test classpath and source
	 * directory on the context class loader, as Maven's project gives them.
	 */
	@Test
	void refusesACustomerThatDoesNotExist() throws Exception {
		TestMojo mojo = new TestMojo(List.of(tempDir.resolve("scripts")), "nobody");
		MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
		ClassLoader loader = Thread.currentThread().getContextClassLoader();
		List<URL> urls = (loader instanceof URLClassLoader urlLoader) ? List.of(urlLoader.getURLs()) : List.of();
		assertAll(() -> assertEquals("Customer nobody does not exist", e.getMessage()),
					() -> assertEquals(List.of(tempDir.toUri().toURL(), new File("src/main/java/").toURI().toURL()), urls),
					() -> assertFalse(Files.exists(output()), "nothing is written"));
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
			assertInstanceOf(LocalDesignRepository.class, new ConvertSailMojo().newRepository());
		}
		finally {
			UtilImpl.APPS_JAR_DIRECTORY = jarDirectory;
			ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", basePath);
		}
	}

	/**
	 * A script or folder that does not exist fails the build with its reason, naming it, and nothing is written.
	 */
	@Test
	void failsTheBuildOnAMissingScript() throws Exception {
		Path missing = tempDir.resolve("missing");
		TestMojo mojo = new TestMojo(List.of(missing), "demo");
		MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
		assertAll(() -> assertEquals("The SAIL suite, script or folder " + missing + " does not exist", e.getMessage()),
					() -> assertInstanceOf(IllegalArgumentException.class, e.getCause()),
					() -> assertFalse(Files.exists(output()), "nothing is written"));
	}

	/**
	 * A failure that is not a problem of the scripts (here a folder the build cannot list) stops the build as an error,
	 * naming the scripts, with the failure as its cause, and nothing is written.
	 */
	@Test
	void wrapsAFolderThatCannotBeListed() throws Exception {
		Path locked = Files.createDirectories(tempDir.resolve("locked"));
		Set<PosixFilePermission> permissions = Files.getPosixFilePermissions(locked);
		TestMojo mojo = new TestMojo(List.of(locked), "demo");
		Files.setPosixFilePermissions(locked, Set.of());
		// a user who reads every folder, such as root, cannot be refused one
		assumeFalse(Files.isReadable(locked), "the folder can still be read");
		MojoExecutionException e;
		try {
			e = assertThrows(MojoExecutionException.class, mojo::execute);
		}
		finally {
			Files.setPosixFilePermissions(locked, permissions);
		}
		MojoExecutionException failure = e;
		assertAll(() -> assertEquals("Failed to convert the SAIL scripts [" + locked + "]", failure.getMessage()),
					() -> assertInstanceOf(UncheckedIOException.class, failure.getCause()),
					() -> assertFalse(Files.exists(output()), "nothing is written"));
	}

	/**
	 * A script in a folder that does not parse (its fourth line holds a step SAIL does not have) fails the build naming
	 * its file and the line, and nothing is written. The script is read against the metadata's schemas, in a project
	 * folder that is the base path.
	 */
	@Test
	void failsTheBuildOnAScriptThatDoesNotParse() throws Exception {
		Path project = project();
		Path scripts = Files.createDirectories(tempDir.resolve("scripts"));
		Path broken = scripts.resolve("broken.xml");
		Files.writeString(broken, """
				<?xml version="1.0" encoding="UTF-8"?>
				<automation uxui="desktop" userAgentType="desktop" testStrategy="Assert" xmlns="http://www.skyve.org/xml/sail">
					<interaction name="Broken">
						<method><noSuchStep /></method>
					</interaction>
				</automation>
				""");
		TestMojo mojo = new TestMojo(List.of(scripts), "demo");

		Object basePath = ReflectionTestUtils.getField(UtilImpl.class, "absoluteBasePath");
		ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", project.toString() + '/');
		String message;
		try {
			message = assertThrows(MojoFailureException.class, mojo::execute).getMessage();
		}
		finally {
			ReflectionTestUtils.setField(UtilImpl.class, "absoluteBasePath", basePath);
		}
		assertAll(() -> assertTrue(message.startsWith(broken + ":4:"), message),
					() -> assertTrue(message.contains("noSuchStep"), message),
					() -> assertFalse(Files.exists(output()), "nothing is written"));
	}

	/**
	 * Writes a project folder holding the metadata's schemas, copied from skyve-war's, as
	 * {@code ValidateStoredDefinitionsMojoTest}'s project does.
	 *
	 * @return the project's folder, the base path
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
		return project;
	}

	/**
	 * Returns where the test goal writes.
	 *
	 * @return the output folder
	 */
	private Path output() {
		return tempDir.resolve("task-drafts");
	}

	/**
	 * The goal with its parameters set as Maven sets them (the project's test classpath the test's folder, the output
	 * folder {@code task-drafts} in it), over a customer {@code demo} with no modules: the repository is the one seam,
	 * as a real one needs the metadata's schemas, which {@code XMLMetaData} loads once per JVM from the base path it
	 * first sees.
	 */
	private final class TestMojo extends ConvertSailMojo {
		private TestMojo(List<Path> scripts, String customerName) throws DependencyResolutionRequiredException {
			MavenProject mavenProject = mock(MavenProject.class);
			when(mavenProject.getTestClasspathElements()).thenReturn(List.of(tempDir.toString()));
			ReflectionTestUtils.setField(this, "project", mavenProject);
			ReflectionTestUtils.setField(this, "srcDir", "src/main/java/");
			ReflectionTestUtils.setField(this, "sailScripts", scripts.stream().map(Path::toFile).toList());
			ReflectionTestUtils.setField(this, "taskDrafts", output().toFile());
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
