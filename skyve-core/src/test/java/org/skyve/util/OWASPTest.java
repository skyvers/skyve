package org.skyve.util;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Objects;

import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.view.TextOutput.Sanitisation;

class OWASPTest {

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseRelaxedAllowsImageSrc() {
		// setup the test data
		String html = "<img src=\"http://localhost:8080/skyve/images/test.gif\" alt=\"Larry\" />";

		// call the method under test
		String result = OWASP.sanitise(Sanitisation.relaxed, html);

		// verify the result
		assertThat("Relaxied sanitiser should not modify the html", result, is(html));
	}

	@Test
	@Disabled("Relaxed sanitiser currently strips data urls, to be enabled once updated")
	@SuppressWarnings("static-method")
	void testSanitiseRelaxedAllowsImageSrcDataUrl() {
		// setup the test data
		String html = "<img src=\"data:image/gif;base64,R0lGODdhMAAwAPAAAAAAAP///ywAAAAAMAAw AAAC8IyPqcvt3wCcDkiLc7C0qwyGHhSWpjQu5yqmCYsapyuvUUlvONmOZtfzgFz ByTB10QgxOR0TqBQejhRNzOfkVJ+5YiUqrXF5Y5lKh/DeuNcP5yLWGsEbtLiOSp a/TPg7JpJHxyendzWTBfX0cxOnKPjgBzi4diinWGdkF8kjdfnycQZXZeYGejmJl ZeGl9i2icVqaNVailT6F5iJ90m6mvuTS4OK05M0vDk0Q4XUtwvKOzrcd3iq9uis F81M1OIcR7lEewwcLp7tuNNkM3uNna3F2JQFo97Vriy/Xl4/f1cf5VWzXyym7PH hhx4dbgYKAAA7\" alt=\"Larry\">";

		// call the method under test
		String result = OWASP.sanitise(Sanitisation.relaxed, html);

		// verify the result
		assertThat("Relaxied sanitiser should not modify the html", result, is(html));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseTextLevel() {
		String html = "<p>Hello <script>alert('xss')</script> World</p>";
		String result = OWASP.sanitise(Sanitisation.text, html);
		assertThat("Text sanitizer should strip all HTML", result, is("Hello  World"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseBasicLevel() {
		String html = "<b>Hello</b> <script>alert('xss')</script> <i>World</i>";
		String result = OWASP.sanitise(Sanitisation.basic, html);
		assertThat("Basic sanitizer should allow basic formatting", result, is("<b>Hello</b>  <i>World</i>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseSimpleLevel() {
		String html = "<div><p>Hello</p><script>alert('xss')</script><p>World</p></div>";
		String result = OWASP.sanitise(Sanitisation.simple, html);
		assertThat("Simple sanitizer should allow basic blocks", result, is("<div><p>Hello</p><p>World</p></div>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseNullInput() {
		String result = OWASP.sanitise(Sanitisation.relaxed, null);
		assertThat("Null input should return null", result, is((String)null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseNullSanitisation() {
		String html = "<p>Hello World</p>";
		String result = OWASP.sanitise(null, html);
		assertThat("Null sanitisation should return original input", result, is(html));
	}

	/**
	 * A message with every kind of content the clients must agree on: an apostrophe, a double quote, a line feed,
	 * bold, a list, a link, and a hostile image and script.
	 */
	static final String MESSAGE = "It's \"quoted\"\n<b>bold</b><ul><li>one</li><li>two</li></ul>" +
									"<a href=\"https://example.com/x?a=1&b=2\">link</a>" +
									"<img src=x onerror=alert(1)><script>alert(2)</script>";

	/**
	 * {@link #MESSAGE} as {@link OWASP#sanitiseMessage(String)} returns it: the markup and link kept, the line feed a
	 * break, the quotes character references, and the image and script gone.
	 */
	static final String MESSAGE_MARKUP = "It&#39;s &#34;quoted&#34;<br /><b>bold</b><ul><li>one</li><li>two</li></ul>" +
											"<a href=\"https://example.com/x?a&#61;1&amp;b&#61;2\" rel=\"nofollow\">link</a>";

	@Test
	@SuppressWarnings("static-method")
	void sanitiseMessageKeepsMarkupAndLinksAndRemovesHostileContent() {
		assertEquals(MESSAGE_MARKUP, OWASP.sanitiseMessage(MESSAGE));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseMessageKeepsEscapedTextAsText() {
		// what {value|EscapedHTML} gives for a hostile value: OWASP.sanitise() would unescape it into a live image
		String escaped = "Value " + OWASP.escapeHtml("<img src=x onerror=alert(1)>") + " is invalid.";
		assertEquals("Value &lt;img src&#61;x onerror&#61;alert(1)&gt; is invalid.", OWASP.sanitiseMessage(escaped));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseMessageRemovesScriptLinksStylesAndHandlers() {
		assertEquals("<b>bold</b> js link",
						OWASP.sanitiseMessage("<b onclick=\"x()\">bold</b> <a href=\"javascript:alert(1)\">js link</a>" +
												"<style>b {color: red}</style>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseMessageIsIdempotent() {
		assertEquals(MESSAGE_MARKUP, OWASP.sanitiseMessage(MESSAGE_MARKUP));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseMessagePreservesNull() {
		assertNull(OWASP.sanitiseMessage(null));
	}

	@Test
	@SuppressWarnings("static-method")
	void messageTextIsTheTextTheMarkupShows() {
		// an escaped user value reads as typed, once: &amp;lt; is the text &lt;, not <
		assertEquals("It's \"quoted\"\nbold onetwo link typed <i>typed</i> &lt; & done",
						OWASP.messageText("It's \"quoted\"<br /><b>bold</b> <ul><li>one</li><li>two</li></ul> " +
											"<a href=\"https://example.com/\">link</a> typed " + OWASP.escapeHtml("<i>typed</i>") +
											" &amp;lt; &amp; done<script>alert(1)</script><img src=x onerror=alert(2)>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void messageTextOfASanitisedMessageIsItsOriginalText() {
		assertEquals("It's \"quoted\"\nline 2", OWASP.messageText(Objects.requireNonNull(OWASP.sanitiseMessage("It's \"quoted\"\nline 2"))));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeHtml() {
		String html = "<div>Hello & World</div>";
		String result = OWASP.escapeHtml(html);
		assertThat("HTML should be properly escaped", result, is("&lt;div&gt;Hello &amp; World&lt;/div&gt;"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsonString() {
		String json = "Hello \"World\"\nNew Line";
		String result = OWASP.escapeJsonString(json);
		assertThat("JSON string should be properly escaped", result, is("Hello \\\"World\\\"\\nNew Line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void escapeJsonStringEscapesEveryControlCharacter() {
		for (int i = 0; i < 0x20; i++) {
			char control = (char) i;
			String expected = switch (control) {
				case '\b' -> "\\b";
				case '\f' -> "\\f";
				case '\n' -> "\\n";
				case '\r' -> "\\r";
				case '\t' -> "\\t";
				default -> String.format("\\u%04x", Integer.valueOf(control));
			};
			assertEquals(expected, OWASP.escapeJsonString(String.valueOf(control)), "U+" + Integer.toHexString(i));
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void escapeJsonStringPreservesValidUnicodeHtmlAndApostrophes() {
		String value = "O'Brien <b>café</b> \u2028 \u2029 \ud834\udd1e";

		assertEquals(value, OWASP.escapeJsonString(value));
	}

	@Test
	@SuppressWarnings("static-method")
	void escapeJsEscapesJavaScriptStringContent() {
		assertEquals("O\\'Brien \\\"line\\nnext\\\" <\\/script>",
						OWASP.escapeJsString("O'Brien \"line\nnext\" </script>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void escapeJsPreservesNull() {
		assertNull(OWASP.escapeJsString(null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsString() {
		String js = "Hello 'World'\nNew Line";
		String result = OWASP.escapeJsStringWithHtmlFormatting(js);
		assertThat("JS string should be properly escaped", result, is("Hello \\'World\\'<br/>New Line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringWithoutNewlines() {
		String js = "Hello 'World'\nNew Line";
		String result = OWASP.escapeJsStringWithHtmlFormatting(js, true, false);
		assertThat("JS string should be escaped without newlines", result, is("Hello \\'World\\'New Line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringWithoutQuotes() {
		String js = "Hello \"World\"\nNew Line";
		String result = OWASP.escapeJsStringWithHtmlFormatting(js, false, true);
		assertThat("JS string should be escaped without quotes", result, is("Hello \"World\"<br/>New Line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testUnescapeHtmlChars() {
		String html = "&lt;div&gt;Hello &amp; World&lt;/div&gt;";
		String result = OWASP.unescapeHtmlChars(html);
		assertThat("HTML entities should be unescaped", result, is("<div>Hello & World</div>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseAndEscapeHtml() {
		String html = "<p>Hello <script>alert('xss')</script> & World</p>";
		String result = OWASP.sanitiseAndEscapeHtml(Sanitisation.basic, html);
		assertThat("HTML should be sanitized and escaped", result, is("Hello  &amp; World"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameBasic() {
		String result = OWASP.sanitiseFileName("my file.txt");
		assertThat("Safe filename should be returned", result, is("my file.txt"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameStripsPathTraversal() {
		String result = OWASP.sanitiseFileName("../etc/passwd");
		assertNotNull(result, "Result should not be null");
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameNull() {
		String result = OWASP.sanitiseFileName(null);
		assertThat("Null input returns unnamed", result, is("unnamed"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringNullReturnsNull() {
		assertNull(OWASP.escapeJsStringWithHtmlFormatting(null, true, true));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringNoDoubleQuotesNoNewlines() {
		String result = OWASP.escapeJsStringWithHtmlFormatting("say \"hello\"\nworld", false, false);
		assertThat(result, is("say \"hello\"world"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringEscapeDoubleQuotesNoNewlines() {
		String result = OWASP.escapeJsStringWithHtmlFormatting("say \"hello\"\nworld", true, false);
		assertThat(result, is("say &quot;hello&quot;world"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsStringEscapeNewlinesNoDoubleQuotes() {
		String result = OWASP.escapeJsStringWithHtmlFormatting("hello\nworld", false, true);
		assertThat(result, is("hello<br/>world"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testEscapeJsonStringNullReturnsNull() {
		assertNull(OWASP.escapeJsonString(null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseNoneSanitisationReturnsInputUnchanged() {
		String input = "<b>hello</b>";
		String result = OWASP.sanitise(Sanitisation.none, input);
		assertEquals(input, result);
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseAndEscapeHtmlWithNullInput() {
		assertNull(OWASP.sanitiseAndEscapeHtml(Sanitisation.none, null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameStripsNullBytes() {
		String result = OWASP.sanitiseFileName("file\0name.txt");
		assertNotNull(result);
		assertFalse(result.contains("\0"), "Sanitised name should not contain null bytes");
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameEmptyString() {
		String result = OWASP.sanitiseFileName("");
		assertNotNull(result);
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseFileNameStripsOtherControlCharacters() {
		String result = OWASP.sanitiseFileName("20260525 - reno\u0019s bistro - 24.69.png");
		assertEquals("20260525 - renos bistro - 24.69.png", result);
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsEmptyRows() {
		// Empty rows list — should complete without error
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		MetaDataQueryColumn col = mock(MetaDataQueryColumn.class);
		when(col.getBinding()).thenReturn("name");
		when(col.isEscape()).thenReturn(Boolean.FALSE);
		when(col.getSanitise()).thenReturn(null);
		columns.add(col);

		// Should not throw
		assertDoesNotThrow(() -> OWASP.sanitiseAndEscapeListModelRows(new ArrayList<>(), columns, Boolean.TRUE.booleanValue()));
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsSkipsNonProjectedColumn() {
		// Non-projected MetaDataQueryProjectedColumn — should continue (skip)
		Bean row = mock(Bean.class);

		MetaDataQueryProjectedColumn col = mock(MetaDataQueryProjectedColumn.class);
		when(col.isProjected()).thenReturn(Boolean.FALSE);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		// Should not throw; should skip and not call any binding methods
		OWASP.sanitiseAndEscapeListModelRows(rows, columns, Boolean.FALSE.booleanValue());
		verify(col, never()).getBinding();
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsNoSanitisationNeeded() {
		// escape=false, sanitise=null — should skip the sanitisation block
		Bean row = mock(Bean.class);

		MetaDataQueryColumn col = mock(MetaDataQueryColumn.class);
		when(col.getBinding()).thenReturn("name");
		when(col.isEscape()).thenReturn(Boolean.FALSE);
		when(col.getSanitise()).thenReturn(null);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		// Should not throw; no value resolution needed
		assertDoesNotThrow(() -> OWASP.sanitiseAndEscapeListModelRows(rows, columns, Boolean.FALSE.booleanValue()));
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsUsesNameWhenBindingNull() {
		// binding=null → falls back to getName()
		Bean row = mock(Bean.class);

		MetaDataQueryColumn col = mock(MetaDataQueryColumn.class);
		when(col.getBinding()).thenReturn(null);
		when(col.getName()).thenReturn("title");
		when(col.isEscape()).thenReturn(Boolean.FALSE);
		when(col.getSanitise()).thenReturn(null);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		// Should not throw; no sanitisation since escape=false, sanitise=null
		OWASP.sanitiseAndEscapeListModelRows(rows, columns, Boolean.FALSE.booleanValue());
		// Verify that getName() was called as fallback
		verify(col).getName();
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsThrowsWhenColumnToEscapeHasNoBindingOrName() {
		Bean row = mock(Bean.class);

		MetaDataQueryColumn col = mock(MetaDataQueryColumn.class);
		when(col.getBinding()).thenReturn(null);
		when(col.getName()).thenReturn(null);
		when(col.isEscape()).thenReturn(Boolean.TRUE);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		assertThrows(MetaDataException.class, () -> OWASP.sanitiseAndEscapeListModelRows(rows, columns, true));
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void testSanitiseAndEscapeListModelRowsIgnoresColumnWithNoBindingOrNameWhenNotEscaping() {
		Bean row = mock(Bean.class);

		MetaDataQueryColumn col = mock(MetaDataQueryColumn.class);
		when(col.getBinding()).thenReturn(null);
		when(col.getName()).thenReturn(null);
		when(col.isEscape()).thenReturn(Boolean.FALSE);
		when(col.getSanitise()).thenReturn(null);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		assertDoesNotThrow(() -> OWASP.sanitiseAndEscapeListModelRows(rows, columns, true));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSanitiseAndEscapeListModelRowsSanitisesStringValueWithEscape() {
		// escape=true with DynamicBean containing a string — exercises the sanitise+escape branch
		DynamicBean row = new DynamicBean("test", "Contact", new HashMap<>());
		row.putDynamic("name", "<script>alert('xss')</script>");

		MetaDataQueryProjectedColumnImpl col = new MetaDataQueryProjectedColumnImpl();
		col.setBinding("name");
		col.setEscape(true);

		List<Bean> rows = new ArrayList<>();
		rows.add(row);
		List<MetaDataQueryColumn> columns = new ArrayList<>();
		columns.add(col);

		OWASP.sanitiseAndEscapeListModelRows(rows, columns, true);
			// The value should have been sanitised; script tag content is stripped
			Object value = row.getDynamic("name");
			assertNull(value);
	}

	// ---- sanitiseLog ----

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesCarriageReturn() {
		assertThat(OWASP.sanitiseLog("before\rafter"), is("before_after"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesLineFeed() {
		assertThat(OWASP.sanitiseLog("line1\nline2"), is("line1_line2"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesCrLfSequence() {
		assertThat(OWASP.sanitiseLog("head\r\nINFO fake-line"), is("head__INFO fake-line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesTab() {
		assertThat(OWASP.sanitiseLog("col1\tcol2"), is("col1_col2"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesNulChar() {
		assertThat(OWASP.sanitiseLog("be\u0000fore"), is("be_fore"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesDelChar() {
		assertThat(OWASP.sanitiseLog("be\u007fore"), is("be_ore"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesOtherControlChars() {
		assertThat(OWASP.sanitiseLog("a\u0001b\u001fc"), is("a_b_c"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesC1ControlsIncludingNextLine() {
		assertThat(OWASP.sanitiseLog("a\u0080b\u0085c\u009fd"), is("a_b_c_d"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesLineAndParagraphSeparators() {
		assertThat(OWASP.sanitiseLog("head\u2028INFO fake\u2029line"), is("head_INFO fake_line"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReplacesBidirectionalControls() {
		assertThat(OWASP.sanitiseLog("a\u202ab\u202ec\u2066d\u2069e"), is("a_b_c_d_e"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogKeepsTheCharactersNextToTheRanges() {
		String kept = "\u00a0\u00e9\u2027\u202f\u2065\u206a\u200e";
		assertThat(OWASP.sanitiseLog(kept), is(kept));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogDoesNotModifyCleanString() {
		String clean = "A perfectly normal log message.";
		assertThat(OWASP.sanitiseLog(clean), is(clean));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseLogReturnsNullForNullInput() {
		assertNull(OWASP.sanitiseLog(null));
	}

	// ---- sanitise keeps escaped text as text ----

	/** An entity-encoded tag, as stored text, after the sanitiser re-encodes it. */
	private static final String ENCODED_IMG = "&lt;img src&#61;x onerror&#61;alert(1)&gt;";

	/** Text with every character the sanitiser encodes. */
	private static final String SPECIAL_TEXT = "Tom & Jerry's \"5 < 6\" a@b.com x=y+z `q` > 4";

	@Test
	@SuppressWarnings("static-method")
	void sanitiseKeepsAnEncodedTagAsTextForEveryPolicy() {
		for (Sanitisation policy : new Sanitisation[] {Sanitisation.text, Sanitisation.basic, Sanitisation.simple, Sanitisation.relaxed}) {
			String result = Objects.requireNonNull(OWASP.sanitise(policy, ENCODED_IMG));
			assertEquals(ENCODED_IMG, result, policy.toString());
			assertFalse(result.contains("<"), policy.toString());
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseDoesNotDecodeADoublyEncodedTag() {
		assertEquals("&amp;lt;b&amp;gt;", OWASP.sanitise(Sanitisation.relaxed, "&amp;lt;b&amp;gt;"));
		assertEquals("&amp;lt;b&amp;gt;", OWASP.sanitise(Sanitisation.text, "&amp;lt;b&amp;gt;"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseKeepsQuotesEncodedSoTheResultCannotLeaveAnAttribute() {
		String result = OWASP.sanitise(Sanitisation.text, "x\" onmouseover=\"alert(1)");
		assertEquals("x&#34; onmouseover&#61;&#34;alert(1)", result);
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseKeepsAllowedMarkupAndEncodesItsText() {
		assertEquals("<b>Tom &amp; Jerry&#39;s</b>", OWASP.sanitise(Sanitisation.basic, "<b>Tom & Jerry's</b>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitisedTextUnescapesToTheOriginalText() {
		assertEquals(SPECIAL_TEXT, OWASP.unescapeHtmlChars(OWASP.sanitise(Sanitisation.text, SPECIAL_TEXT)));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseToTextPassesNullThrough() {
		assertNull(OWASP.sanitiseToText(Sanitisation.text, null));
		assertEquals("<b>kept</b>", OWASP.sanitiseToText(null, "<b>kept</b>"));
		assertEquals("<b>kept</b>", OWASP.sanitiseToText(Sanitisation.none, "<b>kept</b>"));
		assertEquals("Tom & Jerry", OWASP.sanitiseToText(null, "Tom &amp; Jerry"));
		assertEquals("Tom & Jerry", OWASP.sanitiseToText(Sanitisation.none, "Tom &amp; Jerry"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseToTextGivesTheOriginalCharactersOnce() {
		assertEquals(SPECIAL_TEXT, OWASP.sanitiseToText(Sanitisation.text, SPECIAL_TEXT));
		assertEquals("&lt;b&gt;", OWASP.sanitiseToText(Sanitisation.text, "&amp;lt;b&amp;gt;"));
		assertEquals("a\uD83D\uDE00b", OWASP.sanitiseToText(Sanitisation.relaxed, "a\uD83D\uDE00b"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseToTextStripsScripts() {
		assertEquals("Hello  World", OWASP.sanitiseToText(Sanitisation.text, "<p>Hello <script>alert('x')</script> World</p>"));
		assertEquals("<b>Tom & Jerry</b>", OWASP.sanitiseToText(Sanitisation.basic, "<b>Tom &amp; Jerry</b><script>alert(1)</script>"));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseAndEscapeHtmlShowsEachOriginalCharacterOnce() {
		assertEquals("Tom &amp; Jerry&#39;s &#34;5 &lt; 6&#34; a@b.com x=y+z `q` &gt; 4",
						OWASP.sanitiseAndEscapeHtml(Sanitisation.text, SPECIAL_TEXT));
		// the text "&lt;b&gt;" is shown as that text, not as "<b>"
		assertEquals("&amp;lt;b&amp;gt;", OWASP.sanitiseAndEscapeHtml(Sanitisation.text, "&amp;lt;b&amp;gt;"));
		assertEquals(ENCODED_IMG.replace("&#61;", "="), OWASP.sanitiseAndEscapeHtml(Sanitisation.relaxed, ENCODED_IMG));
	}

	@Test
	@SuppressWarnings("static-method")
	void sanitiseAndEscapeHtmlWithoutAPolicyEscapesTheContentAsItIs() {
		assertEquals("&amp;lt;b&amp;gt;", OWASP.sanitiseAndEscapeHtml(null, "&lt;b&gt;"));
		assertEquals("&amp;lt;b&amp;gt;", OWASP.sanitiseAndEscapeHtml(Sanitisation.none, "&lt;b&gt;"));
	}

	@Test
	@SuppressWarnings("static-method")
	void unescapeHtmlCharsDecodesEachSanitiserEntityOnce() {
		assertEquals("\"&'+<=>@`", OWASP.unescapeHtmlChars("&#34;&amp;&#39;&#43;&lt;&#61;&gt;&#64;&#96;"));
		assertEquals("&lt;b&gt;", OWASP.unescapeHtmlChars("&amp;lt;b&amp;gt;"));
		assertEquals("&#34; &amp; &", OWASP.unescapeHtmlChars("&amp;#34; &amp;amp; &"));
		assertEquals("&nbsp; &#60; &", OWASP.unescapeHtmlChars("&nbsp; &#60; &amp;"));
	}

	@Test
	@SuppressWarnings("static-method")
	void unescapeHtmlCharsDecodesTheSanitisersReferencesToSupplementaryCharacters() {
		String emoji = "a\uD83D\uDE00b"; // a, U+1F600, b
		assertEquals("a&#x1f600;b", OWASP.sanitise(Sanitisation.text, emoji));
		assertEquals(emoji, OWASP.unescapeHtmlChars(OWASP.sanitise(Sanitisation.text, emoji)));
		assertEquals(emoji, OWASP.unescapeHtmlChars("a&#128512;b"));
		assertEquals(emoji, OWASP.unescapeHtmlChars("a&#X1F600;b"));
		// not a reference to a supplementary character, or not a whole one
		for (String text : new String[] {"&#x;", "&#;", "&#x1f600", "&#xzz;", "&#", "&", "&#x1f6001f600;", "&#x110000;", "&#xffff;",
											"&#xFFFFFFFF;", "&#x80000000;", "&#999999999;", "&#1114112;", "&#" + "9".repeat(40) + ";",
											"&#x" + "f".repeat(40) + ";"}) {
			assertEquals(text, OWASP.unescapeHtmlChars(text), text);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void unescapeHtmlCharsReturnsContentWithoutAReferenceAsItIs() {
		String text = "Tom and Jerry";
		assertSame(text, OWASP.unescapeHtmlChars(text));
	}

	@Test
	@SuppressWarnings("static-method")
	void listRowsGiveAnUnescapedColumnTheSanitisedHtml() {
		DynamicBean row = listRow("<p>&amp;lt;img src=x onerror=alert(1)&amp;gt;</p>");
		OWASP.sanitiseAndEscapeListModelRows(List.<Bean>of(row), List.of(listColumn(false)), false);
		assertEquals("<p>&amp;lt;img src&#61;x onerror&#61;alert(1)&amp;gt;</p>", row.getDynamic("value"));
	}

	@Test
	@SuppressWarnings("static-method")
	void listRowsGiveAClientEscapedColumnThePlainText() {
		DynamicBean row = listRow(SPECIAL_TEXT);
		OWASP.sanitiseAndEscapeListModelRows(List.<Bean>of(row), List.of(listColumn(true)), false);
		assertEquals(SPECIAL_TEXT, row.getDynamic("value"));
	}

	@Test
	@SuppressWarnings("static-method")
	void listRowsEscapeAServerEscapedColumnOnce() {
		DynamicBean row = listRow(SPECIAL_TEXT);
		OWASP.sanitiseAndEscapeListModelRows(List.<Bean>of(row), List.of(listColumn(true)), true);
		assertEquals("Tom &amp; Jerry&#39;s &#34;5 &lt; 6&#34; a@b.com x=y+z `q` &gt; 4", row.getDynamic("value"));
	}

	private static DynamicBean listRow(String value) {
		DynamicBean result = new DynamicBean("test", "Contact", new HashMap<>());
		result.putDynamic("value", value);
		return result;
	}

	private static MetaDataQueryColumn listColumn(boolean escape) {
		MetaDataQueryProjectedColumnImpl result = new MetaDataQueryProjectedColumnImpl();
		result.setBinding("value");
		result.setEscape(escape);
		result.setSanitise(Sanitisation.relaxed);
		return result;
	}
}
