package org.skyve.cockpit;

/**
 * Holds which of a user's items the cockpit asks an {@link InboxProvider} for: at most {@code limit} items, starting
 * at {@code offset} in the provider's own order.
 *
 * <p>The cockpit pages by offset, from 0 up to 1,000, and asks for one more item than it shows, to learn whether there
 * are more; so the provider must return at most {@code limit} items. An item removed between two pages shifts the next
 * page by one, which the panel puts right by fetching again from the start.
 *
 * @param offset	The index of the first item to return, from 0.
 * @param limit	The most items to return, at least 1.
 */
public record InboxPage(int offset, int limit) {
	// the values only
}
