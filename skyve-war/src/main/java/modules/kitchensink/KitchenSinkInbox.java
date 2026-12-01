package modules.kitchensink;

import java.util.List;
import java.util.concurrent.ConcurrentHashMap;

import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxPage;
import org.skyve.cockpit.InboxProvider;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * The kitchen sink's inbox provider: a stand-in for a real one, such as Skyve Flows', and an example for a provider
 * author. {@link KitchenSinkInboxObserver} registers it for the {@code demo} customer, and the kitchen sink's Fill My
 * Inbox, Clear My Inbox and Break My Inbox actions change what it holds for the signed-in user.
 *
 * <p>It holds each user's items in memory, and nothing for a user until an action gives them some, so by default it
 * adds nothing to anyone's badge. What it holds lasts until a Clear My Inbox or a restart, and is this server's only.
 * Its actions call {@link org.skyve.cockpit.Cockpit#inboxChanged(User)} after the change, as a provider that reads a
 * table would have them do: the push is sent once the action's transaction commits, when a table's change would be
 * visible too.
 *
 * <p>A real provider would count and list with a query, such as
 * {@code CORE.getPersistence().newDocumentQuery(...)}, which runs with the signed-in user's own permissions, and would
 * leave out what the user can open in no UX/UI ({@link org.skyve.cockpit.Cockpit#canOpen(User,
 * org.skyve.cockpit.InboxLink)}) in both; this one keeps such an item, to show how the panel shows it.
 *
 * <p>Thread-safe: each user's state is an immutable value, replaced whole in a {@link ConcurrentHashMap}.
 */
public final class KitchenSinkInbox implements InboxProvider {
	/** The provider's name, which is also its group's heading in the Inbox tab. */
	public static final String PROVIDER_NAME = "Kitchen sink inbox";

	/** The one provider, which the observer registers and the actions change. */
	public static final KitchenSinkInbox INSTANCE = new KitchenSinkInbox();

	/**
	 * What the provider holds for one user.
	 *
	 * @param items	The user's items, in order; immutable.
	 * @param broken	Whether counting and listing the user's items fail.
	 */
	private record Held(@Nonnull List<InboxItem> items, boolean broken) {
		// the values only
	}

	/** Each user's state, by user id; a user with none holds no items. */
	private final ConcurrentHashMap<String, Held> held = new ConcurrentHashMap<>();

	/**
	 * Disallows instantiation: use {@link #INSTANCE}.
	 */
	private KitchenSinkInbox() {
		// one instance
	}

	/**
	 * Returns {@value #PROVIDER_NAME}.
	 *
	 * @return	The name.
	 */
	@Override
	public @Nonnull String name() {
		return PROVIDER_NAME;
	}

	/**
	 * Counts the items the user holds.
	 *
	 * @param user	The signed-in user.
	 * @return	The number of the user's items.
	 * @throws IllegalStateException	when the user's inbox is broken.
	 */
	@Override
	public long count(@Nonnull User user) {
		return itemsOf(user).size();
	}

	/**
	 * Returns the user's items from the page's offset, at most its limit of them.
	 *
	 * @param user	The signed-in user.
	 * @param page	Which items to return.
	 * @return	The items; empty when the offset is past the last item.
	 * @throws IllegalStateException	when the user's inbox is broken.
	 */
	@Override
	public @Nonnull List<InboxItem> items(@Nonnull User user, @Nonnull InboxPage page) {
		List<InboxItem> items = itemsOf(user);
		int from = Math.min(page.offset(), items.size());
		int to = (int) Math.min((long) from + page.limit(), items.size());
		return items.subList(from, to);
	}

	/**
	 * Gives the user these items, in place of any they held. A broken inbox stays broken.
	 *
	 * <p>Side effects: does not tell the cockpit; the caller calls
	 * {@link org.skyve.cockpit.Cockpit#inboxChanged(User)}.
	 *
	 * @param user	The user.
	 * @param items	The items, in the order the user sees them; copied.
	 */
	public void fill(@Nonnull User user, @Nonnull List<InboxItem> items) {
		List<InboxItem> copy = List.copyOf(items);
		held.compute(user.getId(), (id, old) -> new Held(copy, (old != null) && old.broken()));
	}

	/**
	 * Breaks the user's inbox, so that counting and listing their items throw, as a failing provider's would. Their
	 * items are kept.
	 *
	 * <p>Side effects: does not tell the cockpit; the caller calls
	 * {@link org.skyve.cockpit.Cockpit#inboxChanged(User)}.
	 *
	 * @param user	The user.
	 */
	public void fail(@Nonnull User user) {
		held.compute(user.getId(), (id, old) -> new Held((old == null) ? List.of() : old.items(), true));
	}

	/**
	 * Empties the user's inbox and mends it if it was broken: the provider then holds nothing for the user.
	 *
	 * <p>Side effects: does not tell the cockpit; the caller calls
	 * {@link org.skyve.cockpit.Cockpit#inboxChanged(User)}.
	 *
	 * @param user	The user.
	 */
	public void clear(@Nonnull User user) {
		held.remove(user.getId());
	}

	/**
	 * Returns the items the user holds.
	 *
	 * @param user	The user.
	 * @return	The items; immutable, and empty for a user it holds nothing for.
	 * @throws IllegalStateException	when the user's inbox is broken.
	 */
	private @Nonnull List<InboxItem> itemsOf(@Nonnull User user) {
		Held result = held.get(user.getId());
		if (result == null) {
			return List.of();
		}
		if (result.broken()) {
			throw new IllegalStateException("The kitchen sink inbox was broken on purpose by Break My Inbox");
		}
		return result.items();
	}
}
