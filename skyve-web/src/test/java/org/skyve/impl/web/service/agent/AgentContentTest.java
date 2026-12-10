package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.content.AttachmentContent;

/**
 * Tests {@link AgentContent}'s helpers: a media type without its parameters, a stored file's description, and the
 * length base64 decodes to.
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
}
