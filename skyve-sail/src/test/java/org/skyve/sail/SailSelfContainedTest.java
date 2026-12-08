package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.fail;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

/**
 * Guards that this jar never refers to an application's own code: the {@code util} test bases, which
 * {@code skyve:assemble} copies into each application as source that a project may customise, or a module's code
 * ({@code modules.*}). The bases depend on the jar, never the other way round, so a customised base can never break it.
 * The compiler catches a reference in code, as neither is on this module's classpath; this test also catches one in a
 * string (a class loaded by name, or a resource path), which would only fail at run time in an application.
 *
 * <p>Every line of {@code src/main/java} and {@code src/main/resources} is read, comments included: the jar's Javadoc
 * cannot link to them either. A reference is a package followed by a class ({@code util.AbstractH2Test},
 * {@code modules.admin.domain.User}) or a folder ({@code util/}, {@code modules/admin}). A dotted name that no class
 * follows passes, such as the {@code "util."} prefix by which {@link SailMedia} skips the bases' stack frames.
 */
class SailSelfContainedTest {
	/** The sources that make up the jar. */
	private static final List<Path> SOURCES = List.of(Path.of("src", "main", "java"), Path.of("src", "main", "resources"));
	/** What the jar must not refer to, by what it is. */
	private static final Map<String, Pattern> REFUSED = Map.of("the util test bases", reference("util"),
																"an application's module", reference("modules"));

	@Test
	@SuppressWarnings("static-method")
	void theJarRefersToNoTestBaseAndNoModule() throws IOException {
		List<Path> files = new ArrayList<>();
		for (Path source : SOURCES) {
			try (Stream<Path> walk = Files.walk(source)) {
				walk.filter(Files::isRegularFile).sorted().forEach(files::add);
			}
		}
		assertFalse(files.isEmpty(), "No harness files found under " + SOURCES.get(0).toAbsolutePath());

		List<Executable> checks = new ArrayList<>();
		for (Path file : files) {
			List<String> lines = Files.readAllLines(file, StandardCharsets.ISO_8859_1);
			for (int i = 0; i < lines.size(); i++) {
				String line = lines.get(i);
				int number = i + 1;
				for (Map.Entry<String, Pattern> refused : REFUSED.entrySet()) {
					Matcher matcher = refused.getValue().matcher(line);
					if (matcher.find()) {
						checks.add(() -> fail(String.format("%s:%d refers to %s (%s): %s",
																file, Integer.valueOf(number), refused.getKey(), matcher.group(), line.trim())));
					}
				}
			}
		}
		assertAll("The jar (src/main/java and src/main/resources) refers to an application's own code", checks);
	}

	/**
	 * Returns the pattern of a reference to a top level package or folder: as a folder ({@code name/}, also as an
	 * absolute classpath path {@code /name/}), or as a package followed by any sub-packages and a class name, which
	 * starts with a capital ({@code name.sub.Type}). A folder of the same name deeper in a path ({@code org/skyve/util/},
	 * {@code ../util/}) or package ({@code org.skyve.util.Util}) is not a reference.
	 */
	private static Pattern reference(String name) {
		String quoted = Pattern.quote(name);
		return Pattern.compile("(?<![\\w.])(?<![\\w.]/)" + quoted + "/|(?<![\\w.])" + quoted + "(?:\\.[a-z]\\w*)*\\.(?=[A-Z])");
	}
}
