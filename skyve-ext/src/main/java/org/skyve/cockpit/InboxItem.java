package org.skyve.cockpit;

import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Holds one thing that waits for a user to act on, as an {@link InboxProvider} returns it.
 *
 * <p>An item with a blank {@code id} or {@code title}, or an {@code id} longer than 36 characters, is dropped and
 * logged. {@code title} and {@code subtitle} are plain text: the panel never reads them as markup, so a title with
 * {@code <b>} shows the characters. They are cut with an ellipsis at 200 and 300 characters. {@code due} is optional.
 *
 * <p>The cockpit checks the {@code link} against the customer's metadata and builds the URL itself. A link that does
 * not check out is not sent: the item is shown without a link, and a warning names the provider and the item. Nor is
 * the item a link when the user can open its target in no UX/UI: a provider leaves such an item out (see
 * {@link InboxProvider}).
 *
 * <p>The panel shows a provider's text to the user it was made for: a provider should not put a record's text in a
 * title when the user may not see that record.
 *
 * <p>Providers construct it directly. A record can keep its older constructors when a component is added, so a later
 * version can add one without breaking a provider that calls {@code new InboxItem(...)} with these five.
 *
 * @param id	Identifies the item among the provider's items for this user, such as the bizId of the record it is
 * 				about; not blank, and at most 36 characters, a bizId's length. The panel shows an item once for each
 * 				id.
 * @param title	What waits, as plain text; not blank.
 * @param subtitle	A second line of plain text, or {@code null} for none.
 * @param due	When the item is due, or {@code null} when it has no due time. The panel marks an item overdue once
 * 				this time has passed.
 * @param link	Where the item is actioned: a record's edit view or a list (see {@link InboxLink}).
 */
public record InboxItem(@Nonnull String id,
						@Nonnull String title,
						@Nullable String subtitle,
						@Nullable Timestamp due,
						@Nonnull InboxLink link) {
	// the values only
}
