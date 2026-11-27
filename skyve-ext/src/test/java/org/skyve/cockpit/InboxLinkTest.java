package org.skyve.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import org.junit.jupiter.api.Test;

/**
 * Tests the shapes of the three kinds of inbox link.
 */
@SuppressWarnings("static-method")
class InboxLinkTest {
	@Test
	void aRecordLinkHasADocumentAndABizIdAndNoQuery() {
		InboxLink link = InboxLink.edit("admin", "Contact", "abc-123");

		assertEquals("admin", link.module());
		assertEquals("Contact", link.document());
		assertNull(link.query());
		assertEquals("abc-123", link.bizId());
	}

	@Test
	void aListLinkHasADocumentOnly() {
		InboxLink link = InboxLink.list("admin", "Contact");

		assertEquals(new InboxLink("admin", "Contact", null, null), link);
	}

	@Test
	void aQueryLinkHasAQueryOnly() {
		InboxLink link = InboxLink.query("admin", "qTags");

		assertEquals("admin", link.module());
		assertNull(link.document());
		assertEquals("qTags", link.query());
		assertNull(link.bizId());
	}
}
