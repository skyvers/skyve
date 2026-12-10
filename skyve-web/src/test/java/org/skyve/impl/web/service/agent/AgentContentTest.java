package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.content.AttachmentContent;
import org.skyve.impl.web.content.UploadCategory;

/**
 * Tests {@link AgentContent}'s helpers: a media type without its parameters, a stored file's description, the length
 * base64 decodes to, the image signatures an image block needs, a text file's text, the refusal of control characters
 * in a file's name and media type, and the longest base64 attach's schema allows.
 */
class AgentContentTest {
	/**
	 * A media type loses its parameters and case, and a missing or blank one is unknown.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aMediaTypeIsBareAndLowerCase() {
		assertAll(() -> assertEquals("image/png", AgentContent.mediaType("Image/PNG; charset=binary")),
					() -> assertEquals("application/pdf", AgentContent.mediaType("application/pdf")),
					() -> assertEquals(AgentContent.UNKNOWN_CONTENT_TYPE, AgentContent.mediaType(null)),
					() -> assertEquals(AgentContent.UNKNOWN_CONTENT_TYPE, AgentContent.mediaType("  ; q=1")));
	}

	/**
	 * A stored file with no name, type or length is described as content of an unknown type and no size.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aFileWithNothingKnownIsDescribedAsUnknownContent() {
		AttachmentContent content = new AttachmentContent("demo", "kitchensink", "UploadFixture", null, "u", "b", "contentLinkNone");
		assertEquals(Map.of(AgentContent.FILE_NAME_KEY, "content",
							AgentContent.CONTENT_TYPE_KEY, AgentContent.UNKNOWN_CONTENT_TYPE,
							AgentContent.SIZE_KEY, Long.valueOf(0L)),
						AgentContent.describe(content));
	}

	/**
	 * The decoded length counts three bytes for every four characters, less one for each of at most two pads.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void theDecodedLengthAllowsForPadding() {
		assertAll(() -> assertEquals(0L, AgentContent.decodedLength("")),
					() -> assertEquals(0L, AgentContent.decodedLength("==")),
					() -> assertEquals(1L, AgentContent.decodedLength("QQ==")),
					() -> assertEquals(2L, AgentContent.decodedLength("QUI=")),
					() -> assertEquals(3L, AgentContent.decodedLength("QUJD")),
					() -> assertEquals(1L, AgentContent.decodedLength("QQ")));
	}

	/**
	 * Only an image whose bytes start with its claimed format's signature is an image block: not another format's, not
	 * a truncated one, not a RIFF file that is not WebP, and never a type that is not one of the four.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void anImageBlockNeedsTheSignatureOfItsType() {
		byte[] png = {(byte) 0x89, 'P', 'N', 'G', '\r', '\n', 0x1A, '\n', 0};
		byte[] jpeg = {(byte) 0xFF, (byte) 0xD8, (byte) 0xFF, (byte) 0xE0};
		byte[] gif87 = ascii("GIF87a.");
		byte[] gif89 = ascii("GIF89a.");
		byte[] webp = ascii("RIFF\0\0\0\0WEBPVP8 ");
		byte[] wave = ascii("RIFF\0\0\0\0WAVEfmt ");
		assertAll(() -> assertTrue(AgentContent.isImageBlock("image/png", png)),
					() -> assertTrue(AgentContent.isImageBlock("IMAGE/JPEG; q=1", jpeg)),
					() -> assertTrue(AgentContent.isImageBlock("image/gif", gif87)),
					() -> assertTrue(AgentContent.isImageBlock("image/gif", gif89)),
					() -> assertTrue(AgentContent.isImageBlock("image/webp", webp)),
					() -> assertFalse(AgentContent.isImageBlock("image/png", jpeg), "a JPEG that says it is a PNG"),
					() -> assertFalse(AgentContent.isImageBlock("image/png", new byte[] {(byte) 0x89, 'P', 'N', 'G'}), "too short"),
					() -> assertFalse(AgentContent.isImageBlock("image/jpeg", ascii("text"))),
					() -> assertFalse(AgentContent.isImageBlock("image/gif", ascii("GIF88a"))),
					() -> assertFalse(AgentContent.isImageBlock("image/webp", wave), "a RIFF that is not WebP"),
					() -> assertFalse(AgentContent.isImageBlock("image/webp", ascii("RIFF\0\0\0\0WEB")), "too short"),
					() -> assertFalse(AgentContent.isImageBlock("image/svg+xml", ascii("<svg/>"))),
					() -> assertFalse(AgentContent.isImageBlock(null, png)));
	}

	/**
	 * A text, JSON, XML or CSV type's bytes are its text when they decode cleanly in the charset the type names, or in
	 * UTF-8 when it names none, or one Java does not know or that is not a charset name; other bytes, and any other
	 * type, are not text.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void textIsStrictlyDecodedInTheTypesCharset() {
		byte[] words = "h\u00e9llo".getBytes(StandardCharsets.UTF_8);
		byte[] latin = "caf\u00e9".getBytes(StandardCharsets.ISO_8859_1);
		byte[] utf16 = "hi".getBytes(StandardCharsets.UTF_16LE);
		assertAll(() -> assertEquals("h\u00e9llo", AgentContent.text("text/plain", words)),
					() -> assertEquals("caf\u00e9", AgentContent.text("text/csv; charset=ISO-8859-1", latin)),
					() -> assertEquals("hi", AgentContent.text("text/plain; charset=UTF-16LE", utf16), "not h\\0i\\0"),
					() -> assertEquals("hi", AgentContent.text("text/plain;Charset=\"utf-16le\"", utf16), "quoted, any case"),
					() -> assertNull(AgentContent.text("text/plain; charset=UTF-16LE", new byte[] {'h', 0, 'i'}), "an odd byte"),
					() -> assertNull(AgentContent.text("text/plain; charset=US-ASCII", latin), "not ASCII"),
					() -> assertEquals("h\u00e9llo", AgentContent.text("text/plain; charset=no-such-charset", words), "unknown: UTF-8"),
					() -> assertEquals("h\u00e9llo", AgentContent.text("text/plain; charset=not!a!name", words), "illegal: UTF-8"),
					() -> assertEquals("h\u00e9llo", AgentContent.text("application/json", words)),
					() -> assertEquals("h\u00e9llo", AgentContent.text("application/xml", words)),
					() -> assertEquals("h\u00e9llo", AgentContent.text("application/csv", words)),
					() -> assertEquals("h\u00e9llo", AgentContent.text("application/ld+json", words)),
					() -> assertEquals("h\u00e9llo", AgentContent.text("image/svg+xml", words)),
					() -> assertEquals("", AgentContent.text("text/plain", new byte[0])),
					() -> assertNull(AgentContent.text("text/plain", latin), "not UTF-8"),
					() -> assertNull(AgentContent.text("application/pdf", words)),
					() -> assertNull(AgentContent.text(null, words)));
	}

	/**
	 * A file's name may hold no control character, and its media type's parameters only printable characters; a
	 * printable parameter is taken.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void controlCharactersAreRefusedInANameAndAMediaType() {
		String base64 = "QUJD";
		assertAll(() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a\u0000.pdf", "application/pdf", base64)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a\u001F.pdf", "application/pdf", base64)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a\u007F.pdf", "application/pdf", base64)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a\u0085.pdf", "application/pdf", base64)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a.pdf", "application/pdf; x=\u0001", base64)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, refusal("a.pdf", "application/pdf;\tx=1", base64)),
					() -> assertEquals(3, AgentContent.checkedFile("f", "a.pdf", "application/pdf; x=\"y z\"", base64, UploadCategory.content).length));
	}

	/**
	 * Attach's base64 may be as long as a file at the content upload limit in base64, as the body limit allows.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void attachsBase64IsAsLongAsAFileAtTheContentLimit() {
		Map<?, ?> properties = (Map<?, ?>) Objects.requireNonNull(AgentTools.tool(AgentToolNames.ATTACH)).inputSchema().get("properties");
		Map<?, ?> base64 = (Map<?, ?>) properties.get(AgentToolNames.BASE64_KEY);
		assertEquals(Integer.valueOf((int) AgentContent.maximumAttachBase64Length()), base64.get("maxLength"));
	}

	/**
	 * Returns the code checkedFile refuses a file with.
	 */
	private static String refusal(String fileName, String contentType, String base64) {
		return assertThrows(AgentRefusal.class, () -> AgentContent.checkedFile("f", fileName, contentType, base64, UploadCategory.content)).getCode();
	}

	/**
	 * Returns the bytes of ASCII text.
	 */
	private static byte[] ascii(String text) {
		return text.getBytes(StandardCharsets.US_ASCII);
	}
}
