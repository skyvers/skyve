package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;

import org.junit.jupiter.api.Test;

/**
 * Tests the parts the SAIL media pages share ({@link SailMediaHtml}): the page's start, escaping, a description as
 * HTML, durations as shown, and the styles and scripts that are read from the jar's resources.
 */
@SuppressWarnings("static-method")
class SailMediaHtmlTest {
	@Test
	void theStylesAndScriptsAreReadFromTheResources() {
		assertAll(() -> assertTrue(SailMediaHtml.STYLE.startsWith("<style>\n") && SailMediaHtml.STYLE.endsWith("\n</style>\n")),
					() -> assertTrue(SailMediaHtml.STYLE.length() > 40, "pages.css is not empty"),
					() -> assertTrue(SailMediaHtml.PLAYER_STYLE.startsWith("<style>\n") && SailMediaHtml.PLAYER_STYLE.length() > 40),
					() -> assertTrue(SailMediaHtml.PLAYER_SCRIPT.startsWith("<script>") && SailMediaHtml.PLAYER_SCRIPT.endsWith("</script>\n")),
					() -> assertTrue(SailMediaHtml.RUN_NAV_SCRIPT.startsWith("<script src=\"../" + SailMedia.RUNS_ORDER_JS + "\"></script><script>")),
					() -> assertTrue(SailMediaHtml.RUNS_SCRIPT.startsWith("<script>") && SailMediaHtml.RUNS_SCRIPT.length() > 20));
	}

	@Test
	void aPageStartsWithItsEscapedTitleItsExtraHeadAndItsBodyClass() {
		StringBuilder out = new StringBuilder();
		SailMediaHtml.startPage(out, "A <b> & \"c\"", "<meta name=\"x\">", "run");
		String html = out.toString();
		assertAll(() -> assertTrue(html.startsWith("<!DOCTYPE html><html lang=\"en\"><head>"), html),
					() -> assertTrue(html.contains("<title>A &lt;b&gt; &amp; &quot;c&quot;</title>"), html),
					() -> assertTrue(html.contains(SailMediaHtml.STYLE + "<meta name=\"x\"></head>"), html),
					() -> assertTrue(html.endsWith("<body class=\"run\">"), html));
	}

	@Test
	void aPageWithoutABodyClassHasNone() {
		StringBuilder out = new StringBuilder();
		SailMediaHtml.startPage(out, "t", "", null);
		assertTrue(out.toString().endsWith("<body>"), out.toString());
	}

	@Test
	void textIsEscapedForHtml() {
		assertAll(() -> assertEquals("", SailMediaHtml.escape(null)),
					() -> assertEquals("plain", SailMediaHtml.escape("plain")),
					() -> assertEquals("&lt;a href=&quot;x&quot;&gt;it&#39;s &amp; that&lt;/a&gt;", SailMediaHtml.escape("<a href=\"x\">it's & that</a>")));
	}

	@Test
	void aDescriptionIsAParagraphEachInADiv() {
		String html = SailMediaHtml.descriptionHtml("First <one>.\n\nSecond.", "desc");
		assertAll(() -> assertTrue(html.startsWith("<div class=\"desc\">"), html),
					() -> assertTrue(html.contains("<p>First &lt;one&gt;.</p>"), html),
					() -> assertTrue(html.contains("<p>Second.</p>"), html),
					() -> assertTrue(html.endsWith("</div>"), html),
					() -> assertEquals("", SailMediaHtml.descriptionHtml(null, "desc")));
	}

	@Test
	void durationsAreShownInTheUnitThatSuitsThem() {
		assertAll(() -> assertEquals("0 ms", SailMediaHtml.duration(0)),
					() -> assertEquals("250 ms", SailMediaHtml.duration(250)),
					() -> assertEquals("999 ms", SailMediaHtml.duration(999)),
					() -> assertEquals("1.0 s", SailMediaHtml.duration(1000)),
					() -> assertEquals("1.3 s", SailMediaHtml.duration(1340)),
					() -> assertEquals("59.9 s", SailMediaHtml.duration(59_900)),
					() -> assertEquals("1 min 0 s", SailMediaHtml.duration(60_000)),
					() -> assertEquals("2 min 5 s", SailMediaHtml.duration(125_000)),
					() -> assertFalse(SailMediaHtml.duration(125_000).contains(".")));
	}

	/**
	 * A page resource that is not in the jar fails loudly, naming its path. The resource reader is private (the
	 * constants above read their own, which exist), so it is called by reflection.
	 */
	@Test
	void aMissingResourceIsReportedByItsPath() throws NoSuchMethodException {
		Method resource = SailMediaHtml.class.getDeclaredMethod("resource", String.class);
		resource.setAccessible(true);
		InvocationTargetException e = assertThrows(InvocationTargetException.class, () -> resource.invoke(null, "missing.css"));
		assertAll(() -> assertInstanceOf(IllegalStateException.class, e.getCause()),
					() -> assertEquals("The SAIL media resource org/skyve/sail/media/missing.css is not on the classpath", e.getCause().getMessage()));
	}
}
