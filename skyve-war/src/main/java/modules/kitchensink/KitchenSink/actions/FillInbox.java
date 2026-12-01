package modules.kitchensink.KitchenSink.actions;

import java.util.ArrayList;
import java.util.List;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.user.User;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.Contact;
import modules.admin.domain.Notification;
import modules.admin.domain.Tag;
import modules.kitchensink.KitchenSinkInbox;
import modules.kitchensink.domain.KitchenSink;

/**
 * Gives the signed-in user {@value #ITEMS} items in the kitchen sink's inbox ({@link KitchenSinkInbox}), in place of
 * any they had, and tells the cockpit, which pushes to the user's open pages: the change that the cockpit's inbox SAIL
 * tests wait for in the Inbox tab.
 *
 * <p>The items are "Kitchen sink task 1" to {@value #ITEMS}, each "Waiting in the kitchen sink", task n due n - 4.5
 * hours from now, so tasks 1 to 4 are overdue. They show each kind of link: task 3 links to the contacts list, task 4
 * to the tags query's list, task 5 to a module that does not exist (so the panel shows it with no link), task 6 to a
 * notification, on which no role has any permission (so the panel shows it as one the user has no access to), and the
 * rest to the user's contact. With access control on, only the desktop opens the tags list, as its menu item says, so
 * PrimeFaces shows task 4 as a link that may not be available. A real provider would leave tasks 5 and 6 out (see
 * {@link org.skyve.cockpit.Cockpit#canOpen(User, InboxLink)}). Task 2's title holds markup, which the panel must show
 * as its characters.
 */
public class FillInbox implements ServerSideAction<KitchenSink> {
	/** How many items the user is given. */
	public static final int ITEMS = 25;
	/** The start of each item's title, before its number. */
	public static final String TITLE = "Kitchen sink task ";
	/** Each item's subtitle. */
	public static final String SUBTITLE = "Waiting in the kitchen sink";
	/** The markup after task 2's title, which the panel must not read as markup. */
	public static final String MARKUP = "<img src=x onerror=\"window.sailInboxXss = 1\"> **bold**";
	/** The module of task 5's link, which no customer has. */
	public static final String NO_SUCH_MODULE = "noSuchModule";

	/** The bizId of task 6's link: no notification has it, and the panel reads no record to check it. */
	public static final String NO_NOTIFICATION = "no-notification";

	/** The name of the admin module's query of tags. */
	private static final String TAGS_QUERY = "qTags";
	/** Half an hour, in milliseconds: the step between the items' due times. */
	private static final long HALF_HOUR_MILLIS = 30L * 60L * 1000L;

	/**
	 * Fills the user's inbox and tells the cockpit, which pushes to the user once the action's transaction
	 * commits.
	 *
	 * @param bean	The kitchen sink, which the action leaves as it is.
	 * @param webContext	Not used: the user is the thread's.
	 * @return	The kitchen sink.
	 * @throws ValidationException	when the user has no contact for the items to link to; their inbox is unchanged.
	 */
	@Override
	public ServerSideActionResult<KitchenSink> execute(KitchenSink bean, WebContext webContext) {
		User user = CORE.getUser();
		String contactId = user.getContactId();
		if (contactId == null) {
			throw new ValidationException("Fill My Inbox links its items to your contact, and you have no contact.");
		}

		long now = System.currentTimeMillis();
		List<InboxItem> items = new ArrayList<>(ITEMS);
		for (int n = 1; n <= ITEMS; n++) {
			String title = (n == 2) ? (TITLE + n + ' ' + MARKUP) : (TITLE + n);
			Timestamp due = new Timestamp(now + ((2L * n) - 9L) * HALF_HOUR_MILLIS);
			items.add(new InboxItem("task" + n, title, SUBTITLE, due, link(n, contactId)));
		}
		KitchenSinkInbox.INSTANCE.fill(user, items);

		EXT.getCockpit().inboxChanged(user);
		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns the link of task n.
	 *
	 * @param n	The task's number, from 1.
	 * @param contactId	The bizId of the user's contact.
	 * @return	The link.
	 */
	private static @Nonnull InboxLink link(int n, @Nonnull String contactId) {
		return switch (n) {
			case 3 -> InboxLink.list(Contact.MODULE_NAME, Contact.DOCUMENT_NAME);
			case 4 -> InboxLink.query(Tag.MODULE_NAME, TAGS_QUERY);
			case 5 -> InboxLink.edit(NO_SUCH_MODULE, Contact.DOCUMENT_NAME, contactId);
			case 6 -> InboxLink.edit(Notification.MODULE_NAME, Notification.DOCUMENT_NAME, NO_NOTIFICATION);
			default -> InboxLink.edit(Contact.MODULE_NAME, Contact.DOCUMENT_NAME, contactId);
		};
	}
}
