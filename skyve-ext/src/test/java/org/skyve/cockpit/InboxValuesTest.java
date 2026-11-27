package org.skyve.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;

/**
 * Tests the values an inbox provider gives and is given: an item and a page.
 */
@SuppressWarnings("static-method")
class InboxValuesTest {
	@Test
	void anItemHoldsItsValues() {
		Timestamp due = new Timestamp();
		InboxLink link = InboxLink.list("admin", "Contact");
		InboxItem item = new InboxItem("1", "Approve", null, due, link);

		assertEquals("1", item.id());
		assertEquals("Approve", item.title());
		assertNull(item.subtitle());
		assertSame(due, item.due());
		assertSame(link, item.link());
	}

	@Test
	void aPageHoldsItsOffsetAndLimit() {
		InboxPage page = new InboxPage(20, 21);

		assertEquals(20, page.offset());
		assertEquals(21, page.limit());
	}
}
