package org.skyve.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;

/**
 * Tests the shapes of the inbox's public values: the three kinds of link, an item and a page.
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

	@Test
	void anItemAndAPageHoldTheirValues() {
		Timestamp due = new Timestamp();
		InboxLink link = InboxLink.list("admin", "Contact");
		InboxItem item = new InboxItem("1", "Approve", null, due, link);
		InboxPage page = new InboxPage(20, 21);

		assertEquals("1", item.id());
		assertEquals("Approve", item.title());
		assertNull(item.subtitle());
		assertSame(due, item.due());
		assertSame(link, item.link());
		assertEquals(20, page.offset());
		assertEquals(21, page.limit());
	}
}
