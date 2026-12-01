package org.skyve.cockpit;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Holds where an {@link InboxItem} is actioned, as a Skyve view rather than a URL: the edit view of a record, or a
 * list of a document or of a metadata query. Make one with {@link #edit(String, String, String)},
 * {@link #list(String, String)} or {@link #query(String, String)}.
 *
 * <p>The cockpit checks the link against the user's customer's metadata and builds the URL itself, so a provider can
 * never send the panel an arbitrary URL. A record link is valid when the module exists in the customer, has the
 * document (its own or one it references), and the bizId is a plain id (letters, digits, {@code _} and {@code -}, at
 * most 36 characters). A list link is valid when the module exists and has the document, and the document has a
 * default query (it is persistent); a query link when the module exists and has the query. A link must have exactly one
 * of those shapes: any other mix of values is invalid. A link that does not check out is not sent: the item is shown
 * without a link, and a warning names the provider and the item.
 *
 * <p>A record opens by the module that owns its document, as a menu item of the document does, unless the user can open
 * it in a better place by the module the link names (by an access that a role or a view declares).
 *
 * <p>A document's list opens as a menu item of the document does: by the default query that the module declares for the
 * document ({@code ?a=l&m=<module>&q=<query>}). When it declares none, or the user can open the document's list but not
 * that query's in the UX/UI in use, it opens as the router opens {@code ?a=l&m=<module>&q=<document>}: the module's
 * query of that name when it has one, otherwise the default query. SmartClient's desktop opens the default query's list
 * in place when the desktop has it (the user's menu lists it), and otherwise loads the page. Name the query with
 * {@link #query(String, String)} when a module has a query named like a document.
 *
 * <p>The cockpit checks where the user can open the target, by the user's accesses and the permission on the target's
 * document, as the target's page does, and never by the record. When only a UX/UI that is not in use opens it, the item
 * is shown with its link and a note that it may not be available in this view. When no UX/UI does, the item is shown
 * without the link, saying that the user has no access to it, and a warning names the provider and the item: a provider
 * asks {@link Cockpit#canOpen(org.skyve.metadata.user.User, InboxLink)} and leaves such an item out. Whether the user
 * may see the record itself is for the provider's query, and the view applies Skyve's security when it opens.
 *
 * @param module	The module's name.
 * @param document	The document's name, for a record or a document's list; {@code null} for a query's list.
 * @param query	The metadata query's name, for a query's list; {@code null} otherwise.
 * @param bizId	The record's bizId, for a record; {@code null} for a list.
 */
public record InboxLink(@Nonnull String module, @Nullable String document, @Nullable String query, @Nullable String bizId) {
	/**
	 * Links to the edit view of a record.
	 *
	 * @param module	The record's module.
	 * @param document	The record's document.
	 * @param bizId	The record's bizId.
	 * @return	A new link.
	 */
	public static @Nonnull InboxLink edit(@Nonnull String module, @Nonnull String document, @Nonnull String bizId) {
		return new InboxLink(module, document, null, bizId);
	}

	/**
	 * Links to a document's list, as the menu opens it.
	 *
	 * @param module	The module.
	 * @param document	The document to list.
	 * @return	A new link.
	 */
	public static @Nonnull InboxLink list(@Nonnull String module, @Nonnull String document) {
		return new InboxLink(module, document, null, null);
	}

	/**
	 * Links to the list of a metadata query, as the menu opens it.
	 *
	 * @param module	The module that declares the query.
	 * @param query	The query's name.
	 * @return	A new link.
	 */
	public static @Nonnull InboxLink query(@Nonnull String module, @Nonnull String query) {
		return new InboxLink(module, null, query, null);
	}
}
