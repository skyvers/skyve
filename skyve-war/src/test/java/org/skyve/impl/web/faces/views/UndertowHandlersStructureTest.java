package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Pattern;

import org.junit.jupiter.api.Test;

/**
 * Pins the rules in skyve-war's {@code WEB-INF/undertow-handlers.conf}, and the gzip rule quoted in the Skyve 12 notes.
 */
@SuppressWarnings("static-method")
class UndertowHandlersStructureTest {
	/**
	 * The gzip rule: static script, style, SVG, JSON and source maps by suffix, and Faces resources by prefix, with
	 * {@code Vary: Accept-Encoding}, which Undertow's {@code compress} does not add. Pages, servlet responses
	 * (which carry session data next to the rotating CSRF token), {@code /sse} (which must not be buffered), images and
	 * fonts match neither part.
	 */
	private static final String GZIP_RULE = "path-suffix('.js', '.css', '.svg', '.json', '.map') "
			+ "or path-prefix('/jakarta.faces.resource/') -> { header(header=Vary, value=Accept-Encoding); compress }";

	/**
	 * Asserts that the handlers are exactly the gzip rule followed by the two SameSite cookie rules, ignoring comments and
	 * blank lines, so that the rule can neither widen (to pages, {@code /sse}, images or fonts), lose its {@code Vary}
	 * header, nor be dropped without this test failing.
	 */
	@Test
	void gzipRuleComesFirstAndCoversOnlyStaticFilesAndFacesResources() throws IOException {
		List<String> rules = Files.readAllLines(Path.of("src/main/webapp/WEB-INF/undertow-handlers.conf")).stream()
				.map(String::trim)
				.filter(line -> ! (line.isEmpty() || line.startsWith("#")))
				.toList();

		assertEquals(List.of(GZIP_RULE,
								"path-prefix('/')->samesite-cookie(mode=Lax, cookie-pattern=customer)",
								"path-prefix('/')->samesite-cookie('Strict')"),
						rules);
	}

	/**
	 * Asserts that the Skyve 12 notes quote the gzip rule exactly once, as it is in the file.
	 */
	@Test
	void skyve12NotesQuoteTheGzipRuleOnce() throws IOException {
		String notes = Files.readString(Path.of("../docs/skyve-12-changes.md"));

		assertEquals(1, notes.split(Pattern.quote(GZIP_RULE), -1).length - 1, notes);
	}
}
