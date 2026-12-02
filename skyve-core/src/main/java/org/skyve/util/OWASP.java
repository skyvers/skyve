package org.skyve.util;

import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.regex.Pattern;

import org.apache.commons.text.StringEscapeUtils;
import org.owasp.encoder.Encode;
import org.owasp.html.HtmlPolicyBuilder;
import org.owasp.html.PolicyFactory;
import org.owasp.html.Sanitizers;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.util.SafeFileName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.view.TextOutput.Sanitisation;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Provides sanitisation and context-specific output escaping utilities.
 *
 * <p>Sanitisation restricts the content permitted in a value, while escaping encodes a value for a specific output
 * context. Callers must apply the appropriate operation at the appropriate boundary; a value escaped for HTML, JSON,
 * or JavaScript is not interchangeable with a value escaped for another context.
 *
 * <p>Thread-safe: this class is stateless and may be used concurrently.
 *
 * @author mike
 */
public class OWASP {
	private static final PolicyFactory TEXT_SANITIZER = new HtmlPolicyBuilder().toFactory();
	private static final PolicyFactory BASIC_SANITIZER = Sanitizers.FORMATTING;
	private static final PolicyFactory SIMPLE_SANITIZER = BASIC_SANITIZER.and(Sanitizers.BLOCKS);
	private static final PolicyFactory RELAXED_SANITIZER = SIMPLE_SANITIZER.and(Sanitizers.TABLES).and(Sanitizers.IMAGES).and(Sanitizers.LINKS).and(Sanitizers.STYLES);
	// The simple policy and links, for messages shown to the user (see sanitiseMessage())
	private static final PolicyFactory MESSAGE_SANITIZER = SIMPLE_SANITIZER.and(Sanitizers.LINKS);
	// A line break element in any form, for messageText()
	private static final Pattern LINE_BREAK = Pattern.compile("<br\\s*/?>", Pattern.CASE_INSENSITIVE);
	// The control characters, line separators and bidirectional controls that sanitiseLog() replaces
	private static final Pattern LOG_UNSAFE = Pattern.compile("[\\x00-\\x1f\\x7f-\\x9f\\u2028\\u2029\\u202a-\\u202e\\u2066-\\u2069]");

	// from https://github.com/OWASP/java-html-sanitizer/blob/main/src/main/java/org/owasp/html/Encoding.java
	private static final Map<String, String> UNESCAPE_REPLACEMENTS = new TreeMap<>();
	static {
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '\"') + ";", "\"");
		UNESCAPE_REPLACEMENTS.put("&amp;", "&");
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '\'') + ";", "'");
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '+') + ";", "+");
		UNESCAPE_REPLACEMENTS.put("&lt;", "<");
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '=') + ";", "=");
		UNESCAPE_REPLACEMENTS.put("&gt;", ">");
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '@') + ";", "@");
		UNESCAPE_REPLACEMENTS.put("&#" + ((int) '`') + ";", "`");
	}

	/**
	 * Prevents instantiation of this utility class.
	 */
	private OWASP() {
		// nothing to see here
	}

	/**
	 * Sanitises HTML according to the requested policy.
	 *
	 * <p>{@link Sanitisation#text} removes all markup, {@link Sanitisation#basic} permits inline formatting,
	 * {@link Sanitisation#simple} additionally permits block elements, and {@link Sanitisation#relaxed} additionally
	 * permits tables, images, links, and styles. A {@code null} policy or {@link Sanitisation#none} returns the input
	 * unchanged.
	 *
	 * <p>The result is the sanitiser's HTML, character references included: text keeps its {@code &lt;},
	 * {@code &amp;}, {@code &#34;} and so on, so text that was escaped in the input never comes back as markup. It is
	 * safe to output as HTML content. Only the {@link Sanitisation#text} result (which has no tags) is also safe inside
	 * a quoted attribute value; the other policies keep their tags' quoted attributes, so for an attribute, decode the
	 * result and encode it for the attribute. It is not encoded for a URL, JavaScript or JSON context. A caller that
	 * wants the result as plain text (to store it, compare it, put it in a URL, or hand it to something that escapes it
	 * again) decodes it with {@link #unescapeHtmlChars(String)}.
	 *
	 * @param sanitise the sanitisation policy, or {@code null} to leave the input unchanged
	 * @param html the content to sanitise; may be {@code null}
	 * @return the sanitised HTML, the unchanged content when no policy applies, or {@code null} when {@code html} is
	 *         {@code null}
	 */
	@SuppressWarnings("javasecurity:S5131") // false positive: result is not left assigned unless Sanitise is null
	public static @Nullable String sanitise(@Nullable Sanitisation sanitise, @Nullable String html) {
		String result = html;

		if ((html != null) && (sanitise != null)) {
			switch (sanitise) {
			case text:
				result = TEXT_SANITIZER.sanitize(html);
				break;
			case basic:
				result = BASIC_SANITIZER.sanitize(html);
				break;
			case simple:
				result = SIMPLE_SANITIZER.sanitize(html);
				break;
			case relaxed:
				result = RELAXED_SANITIZER.sanitize(html);
				break;
			default:
			}
		}

		return result;
	}

	/**
	 * Sanitises content according to the requested policy and returns it as plain text.
	 *
	 * <p>This is {@link #sanitise(Sanitisation, String)} followed by {@link #unescapeHtmlChars(String)}: markup the
	 * policy does not allow is removed, and the sanitiser's character references are decoded once, so
	 * {@code Tom & Jerry} stays {@code Tom & Jerry}. Use it to store, compare or log a value, or to hand it to
	 * something that escapes it for its own context. The result is text, safe only for a text context: it is never
	 * safe to output as HTML, because text that was escaped in the input is decoded ({@code &lt;b&gt;} becomes
	 * {@code <b>}).
	 *
	 * @param policy the sanitisation policy; {@code null} or {@link Sanitisation#none} removes no markup, but character
	 *        references in the input are still decoded
	 * @param text the content to sanitise; may be {@code null}
	 * @return the sanitised, decoded text, or {@code null} when {@code text} is {@code null}
	 */
	public static @Nullable String sanitiseToText(@Nullable Sanitisation policy, @Nullable String text) {
		return unescapeHtmlChars(sanitise(policy, text));
	}

	/**
	 * Returns a message for the user as the markup that every client renders: the error, growl and message text that
	 * PrimeFaces, SmartClient and the Vue list grid show applied, not escaped.
	 *
	 * <p>Line feeds become line breaks ({@code <br />} in the result), then the text is sanitised with the
	 * {@link Sanitisation#simple} elements
	 * (inline formatting, paragraphs, headings, lists and block quotes) and links ({@code http}, {@code https},
	 * {@code mailto} or relative, given {@code rel="nofollow"}). Everything else is removed: scripts, event handlers,
	 * styles, images and other URL schemes. As with {@link #sanitise(Sanitisation, String)}, the sanitiser's own
	 * character references are kept, so text that the message's author escaped (for example with a
	 * {@code {binding|EscapedHTML}} expression) stays text. The result is markup: an output boundary that is not HTML
	 * must still escape it for its own context (JSON or JavaScript).
	 *
	 * <p>Sanitising a result again gives the same result.
	 *
	 * @param message the message text; may be {@code null}
	 * @return the sanitised markup, or {@code null} when {@code message} is {@code null}
	 */
	public static @Nullable String sanitiseMessage(@Nullable String message) {
		return (message == null) ? null : MESSAGE_SANITIZER.sanitize(message.replace("\n", "<br/>"));
	}

	/**
	 * Returns a message's plain text, for a consumer that shows text rather than markup (the cockpit panel's error
	 * text, a job's log, an upload's problems or a script's {@code alert}).
	 *
	 * <p>Line breaks ({@code <br>} in any form) become line feeds, every other element is removed with its markup
	 * (scripts and styles with their content), and character references (such as the {@code &lt;} of an escaped
	 * user value) are decoded once, so the text reads as the markup would show it. The result is not escaped: the
	 * consumer must escape it for its own output context.
	 *
	 * @param message the message text, markup
	 * @return the plain text
	 */
	public static @Nonnull String messageText(@Nonnull String message) {
		return StringEscapeUtils.unescapeHtml4(TEXT_SANITIZER.sanitize(LINE_BREAK.matcher(message).replaceAll("\n")));
	}

	/**
	 * Replaces the HTML entities emitted by the configured sanitisation policies with their corresponding characters.
	 *
	 * <p>This is a targeted reversal for the entities in the internal replacement table and for the numeric references
	 * ({@code &#x1f600;} or {@code &#128512;}) the sanitiser writes for characters outside the Basic Multilingual Plane,
	 * not a general-purpose HTML entity decoder. It reads the content once from left to right, so a decoded {@code &}
	 * never starts another entity: {@code &amp;lt;} becomes {@code &lt;}, not {@code <}. The result is plain text, not
	 * HTML.
	 *
	 * @param html the content containing supported HTML entities; may be {@code null}
	 * @return the content with supported entities replaced, or {@code null} when {@code html} is {@code null}
	 */
	public static @Nullable String unescapeHtmlChars(@Nullable String html) {
		if ((html == null) || (html.indexOf('&') < 0)) {
			return html;
		}

		StringBuilder result = new StringBuilder(html.length());
		int i = 0;
		int length = html.length();
		while (i < length) {
			int entityLength = 0;
			if (html.charAt(i) == '&') {
				for (Map.Entry<String, String> replacement : UNESCAPE_REPLACEMENTS.entrySet()) {
					String entity = replacement.getKey();
					if (html.startsWith(entity, i)) {
						result.append(replacement.getValue());
						entityLength = entity.length();
						break;
					}
				}
				if (entityLength == 0) {
					entityLength = appendSupplementaryCharacter(html, i, result);
				}
			}
			if (entityLength == 0) {
				result.append(html.charAt(i));
				i++;
			}
			else {
				i += entityLength;
			}
		}
		return result.toString();
	}

	/**
	 * Appends the character of a numeric reference to a character outside the Basic Multilingual Plane, as the
	 * sanitiser writes one, when there is one at {@code start}.
	 *
	 * @param html the content
	 * @param start the index of an {@code &} in {@code html}
	 * @param result where the character is appended
	 * @return the length of the reference appended, or 0 when there is no such reference at {@code start}
	 */
	private static int appendSupplementaryCharacter(@Nonnull String html, int start, @Nonnull StringBuilder result) {
		int length = html.length();
		int i = start + 1;
		if ((i >= length) || (html.charAt(i) != '#')) {
			return 0;
		}
		i++;
		int radix = 10;
		if ((i < length) && ((html.charAt(i) == 'x') || (html.charAt(i) == 'X'))) {
			radix = 16;
			i++;
		}
		// U+10FFFF has 6 hex or 7 decimal digits, so a longer reference is left as it is (and cannot overflow an int)
		int maxDigits = (radix == 16) ? 6 : 7;
		int digits = i;
		while ((i < length) && (i - digits < maxDigits) && (Character.digit(html.charAt(i), radix) >= 0)) {
			i++;
		}
		if ((i == digits) || (i >= length) || (html.charAt(i) != ';')) {
			return 0;
		}
		int codePoint = Integer.parseInt(html, digits, i, radix);
		if ((codePoint < Character.MIN_SUPPLEMENTARY_CODE_POINT) || (codePoint > Character.MAX_CODE_POINT)) {
			return 0;
		}
		result.appendCodePoint(codePoint);
		return i + 1 - start;
	}

	/**
	 * Escapes content for placement in an HTML text context.
	 *
	 * <p>Supported pre-existing HTML entities are decoded before encoding to avoid escaping them a second time. This
	 * method performs output encoding only; it does not sanitise the permitted HTML content.
	 *
	 * @param html the content to escape; may be {@code null}
	 * @return the HTML-escaped content, or {@code null} when {@code html} is {@code null}
	 */
	public static @Nullable String escapeHtml(@Nullable String html) {
		return escapeHtml(html, true);
	}

	/**
	 * Escapes content for an HTML text context, optionally decoding supported entities first.
	 *
	 * @param html the content to escape; may be {@code null}
	 * @param unescapeFirst {@code true} to decode supported HTML entities before escaping
	 * @return the HTML-escaped content, or {@code null} when {@code html} is {@code null}
	 */
	private static @Nullable String escapeHtml(@Nullable String html, boolean unescapeFirst) {
		String result = html;
		if (html != null) {
			if (unescapeFirst) {
				result = unescapeHtmlChars(html);
			}
			result = Encode.forHtml(result);
		}
		return result;
	}
	
	/**
	 * Escapes string content for placement between JSON quotation marks.
	 *
	 * <p>The returned value does not include the surrounding quotation marks. Quotation marks, reverse solidus, and
	 * every control character from U+0000 through U+001F are escaped according to RFC 8259.
	 *
	 * @param value the unescaped string content; may be {@code null}
	 * @return the escaped string content, or {@code null} when {@code value} is {@code null}
	 */
	public static @Nullable String escapeJsonString(@Nullable String value) {
		if (value == null) {
			return null;
		}

		StringBuilder escaped = new StringBuilder(value.length());
		for (int i = 0; i < value.length(); i++) {
			char c = value.charAt(i);
			switch (c) {
			case '"':
				escaped.append("\\\"");
				break;
			case '\\':
				escaped.append("\\\\");
				break;
			case '\b':
				escaped.append("\\b");
				break;
			case '\f':
				escaped.append("\\f");
				break;
			case '\n':
				escaped.append("\\n");
				break;
			case '\r':
				escaped.append("\\r");
				break;
			case '\t':
				escaped.append("\\t");
				break;
			default:
				if (c < 0x20) {
					escaped.append("\\u00")
							.append(Character.forDigit(c >>> 4, 16))
							.append(Character.forDigit(c & 0x0f, 16));
				}
				else {
					escaped.append(c);
				}
				break;
			}
		}
		return escaped.toString();
	}

	/**
	 * Escapes string content for placement between JavaScript quotation marks.
	 *
	 * <p>The returned value does not include the surrounding quotation marks and is safe for either a single-quoted or
	 * double-quoted JavaScript string literal. This method does not encode executable JavaScript source and must not be
	 * used to insert untrusted content outside a string literal.
	 *
	 * @param value the unescaped string content; may be {@code null}
	 * @return the escaped string content, or {@code null} when {@code value} is {@code null}
	 */
	public static @Nullable String escapeJsString(@Nullable String value) {
		return (value == null) ? null : Encode.forJavaScriptBlock(value);
	}

	/**
	 * Applies the JavaScript presentation escaping defaults.
	 *
	 * <p>This escapes reverse solidus and apostrophe characters, replaces quotation marks with HTML entities, and
	 * converts line feeds to {@code <br/>}. It is retained for existing presentation behavior. New JavaScript string
	 * output boundaries should use {@link #escapeJsString(String)}.
	 *
	 * @param value the content to transform; may be {@code null}
	 * @return the transformed content, or {@code null} when {@code value} is {@code null}
	 */
	public static @Nullable String escapeJsStringWithHtmlFormatting(@Nullable String value) {
		return escapeJsStringWithHtmlFormatting(value, true, true);
	}

	/**
	 * Applies configurable JavaScript presentation escaping.
	 *
	 * <p>Reverse solidus and apostrophe characters are always escaped. When {@code escapeDoubleQuotes} is set,
	 * quotation marks become {@code &quot;}. Line feeds become {@code <br/>} when {@code escapeNewLines} is set and
	 * are removed otherwise. This method is not a general JavaScript contextual encoder; new JavaScript string output
	 * boundaries should use {@link #escapeJsString(String)}.
	 *
	 * @param value the content to transform; may be {@code null}
	 * @param escapeDoubleQuotes {@code true} to replace quotation marks with HTML entities
	 * @param escapeNewLines {@code true} to replace line feeds with HTML line breaks; {@code false} to remove them
	 * @return the transformed content, or {@code null} when {@code value} is {@code null}
	 */
	public static @Nullable String escapeJsStringWithHtmlFormatting(@Nullable String value,
													boolean escapeDoubleQuotes,
													boolean escapeNewLines) {
		if (value == null) {
			return null;
		}

		String result = value.replace("\\", "\\\\").replace("'", "\\'");
		if (escapeDoubleQuotes) {
			result = result.replace("\"", "&quot;");
		}
		if (escapeNewLines) {
			result = result.replace("\n", "<br/>");
		}
		else {
			result = result.replace("\n", "");
		}
		return result;
	}

	/**
	 * Sanitises content according to the requested policy and escapes it for an HTML text context.
	 *
	 * <p>When a policy applies, the sanitiser's character references are decoded once before encoding, so the output
	 * shows each original character once. Without a policy the content is encoded as it is.
	 *
	 * @param sanitise the sanitisation policy, or {@code null} to skip sanitisation
	 * @param html the content to sanitise and escape; may be {@code null}
	 * @return the sanitised and HTML-escaped content, or {@code null} when {@code html} is {@code null}
	 */
	public static @Nullable String sanitiseAndEscapeHtml(@Nullable Sanitisation sanitise, @Nullable String html) {
		String result = sanitise(sanitise, html);
		return escapeHtml(result, (sanitise != null) && (! Sanitisation.none.equals(sanitise)));
	}

	/**
	 * Sanitises and optionally HTML-escapes string values in query result rows according to their column metadata.
	 *
	 * <p>Side effects: mutates each matching string binding in {@code rows}. Non-projected projected columns are skipped.
	 * A column is HTML-escaped only when both {@code escape} and the column's escape flag are set; its sanitisation policy
	 * is applied independently when configured. A column without its escape flag is shown as markup, so it gets the
	 * sanitiser's HTML. A column with it is shown as text, so it gets the sanitised text, which the client escapes when
	 * {@code escape} is not set.
	 *
	 * <p>Complexity: O(r * c) binding inspections where r is the number of rows and c is the number of columns.
	 *
	 * @param rows the mutable query result rows; must not be {@code null}
	 * @param columns the metadata describing bindings and output policies; must not be {@code null}
	 * @param escape {@code true} to honour each column's HTML escape flag
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public static void sanitiseAndEscapeListModelRows(@Nonnull List<Bean> rows,
														@Nonnull List<MetaDataQueryColumn> columns,
														boolean escape) {
		for (Bean row : rows) {
			for (MetaDataQueryColumn column : columns) {
				// Don't sanitise columns that are not projected
				if ((column instanceof MetaDataQueryProjectedColumn p) && (! p.isProjected()))  {
					continue;
				}
				
				String key = column.getBinding();
				if (key == null) {
					key = column.getName();
				}

				// escape and sanitise string values if needed
				boolean escapeColumn = escape && column.isEscape();
				Sanitisation sanitiseColumn = column.getSanitise();
				if (escapeColumn || ((sanitiseColumn != null) && (! Sanitisation.none.equals(sanitiseColumn)))) {
					if (key == null) {
						throw new MetaDataException("A query column to escape or sanitise has neither a binding nor a name");
					}
					Object value = BindUtil.get(row, key);
					if (value instanceof String string) {
						string = OWASP.sanitise(sanitiseColumn, string);
						if (escapeColumn) {
							string = OWASP.escapeHtml(string);
						}
						else if (column.isEscape()) { // the client escapes it, so it needs the text
							string = OWASP.unescapeHtmlChars(string);
						}
						BindUtil.set(row, key, string);
					}
				}
			}
		}
	}

	/**
	 * Sanitises the input string to be safe for use in browser-accessible content paths.
	 *
	 * @param input the original file name string; may be {@code null}
	 * @return a sanitised, safe file name string; never {@code null}
	 */
	public static @Nonnull String sanitiseFileName(@Nullable String input) {
		return SafeFileName.sanitise(input);
	}

	/**
	 * Strips control characters from {@code value} to prevent log injection attacks.
	 *
	 * <p>Replaces each character in the ranges U+0000–U+001F and U+007F–U+009F (DEL and the C1
	 * controls, NEL among them), the line and paragraph separators U+2028 and U+2029, and the
	 * bidirectional embeddings, overrides and isolates U+202A–U+202E and U+2066–U+2069 with an
	 * underscore ({@code _}). This covers CR, LF, tab and NUL, the other characters that a log
	 * viewer may take as the start of a line, and those that would show a line's text in another
	 * order than it has, any of which could be used to forge log entries.
	 *
	 * @param value the string to sanitise; may be {@code null}
	 * @return the sanitised string, or {@code null} if {@code value} was {@code null}
	 */
	public static @Nullable String sanitiseLog(@Nullable String value) {
		return value == null ? null : LOG_UNSAFE.matcher(value).replaceAll("_");
	}
}
