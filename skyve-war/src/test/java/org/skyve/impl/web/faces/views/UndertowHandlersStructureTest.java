package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.util.List;

import org.junit.jupiter.api.Test;

/**
 * Pins the rules in skyve-war's {@code WEB-INF/undertow-handlers.conf}, and the gzip rule quoted in the Skyve 12 notes.
 */
@SuppressWarnings("static-method")
class UndertowHandlersStructureTest {
	/** The gzip rule, with the {@code Vary: Accept-Encoding} header that Undertow's {@code compress} does not add. */
	private static final String GZIP_RULE = "path-suffix('.js', '.css', '.svg', '.json', '.map') "
			+ "or (path-prefix('/jakarta.faces.resource/') and path-suffix('.js.xhtml', '.css.xhtml', '.svg.xhtml', '.json.xhtml', '.map.xhtml')) "
			+ "-> { header(header=Vary, value=Accept-Encoding); compress }";

	/** Asserts the handlers are exactly the gzip rule then the two SameSite rules, so the gzip rule cannot widen or lose Vary. */
	@Test
	void gzipRuleComesFirstAndCoversOnlyStaticFilesAndFacesResources() throws IOException {
		List<String> rules = Files.readAllLines(ThemeFaceletsStructureTest.webappRoot().resolve("WEB-INF/undertow-handlers.conf"))
				.stream()
				.map(String::trim)
				.filter(line -> ! (line.isEmpty() || line.startsWith("#")))
				.toList();

		assertEquals(List.of(GZIP_RULE,
								"path-prefix('/')->samesite-cookie(mode=Lax, cookie-pattern=customer)",
								"path-prefix('/')->samesite-cookie('Strict')"),
						rules);
	}

	/** Asserts the Skyve 12 notes quote the gzip rule as it is in the file. */
	@Test
	void skyve12NotesQuoteTheGzipRule() throws IOException {
		String notes = Files.readString(ThemeFaceletsStructureTest.repositoryRoot().resolve("docs/skyve-12-changes.md"));

		assertTrue(notes.contains(GZIP_RULE), "docs/skyve-12-changes.md does not quote the gzip rule");
	}
}
