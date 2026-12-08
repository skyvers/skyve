package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;

/**
 * Ties the harness's Java to the SmartClient helper script. The unit tests of the SmartClient driver fake the page, so
 * they cannot tell that the driver calls a helper function the script no longer defines; this test can.
 */
class SmartClientHelperContractTest {
	/**
	 * Every {@code _sail.name(} that the harness's Java runs in the browser is defined in {@code smartclient-sail.js}
	 * ({@code S.name = ...}).
	 */
	@Test
	@SuppressWarnings("static-method")
	void everyHelperFunctionTheJavaCallsIsDefinedInTheScript() throws IOException {
		Set<String> called = new TreeSet<>();
		// Maven runs a module's tests with the module as the working directory
		try (Stream<Path> sources = Files.walk(Path.of("src/main/java"))) {
			for (Path source : sources.filter(p -> p.toString().endsWith(".java")).toList()) {
				Matcher call = Pattern.compile("_sail\\.(\\w+)\\(").matcher(Files.readString(source, StandardCharsets.UTF_8));
				while (call.find()) {
					called.add(call.group(1));
				}
			}
		}
		Set<String> missing = new TreeSet<>();
		try (InputStream stream = getClass().getClassLoader().getResourceAsStream("org/skyve/sail/smartclient-sail.js")) {
			assertNotNull(stream, "the helper script is on the classpath");
			String script = new String(stream.readAllBytes(), StandardCharsets.UTF_8);
			for (String name : called) {
				if (! Pattern.compile("\\bS\\." + name + "\\s*=").matcher(script).find()) {
					missing.add(name);
				}
			}
		}
		assertFalse(called.isEmpty(), "the Java calls helper functions: has its source folder moved?");
		assertEquals(Set.of(), missing, "helper functions the Java calls that smartclient-sail.js does not define");
	}
}
