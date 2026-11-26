package modules.kitchensink.KitchenSink.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit.NotificationBuilder;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.user.User;
import org.skyve.web.WebContext;

import modules.admin.domain.Contact;
import modules.kitchensink.domain.KitchenSink;

/**
 * Sends the signed-in user a cockpit notification that links to their contact: the server-side push that the cockpit's
 * SAIL tests wait for in the badge, and a record link for them to open. It sends nothing to a user who cannot use the
 * cockpit (see {@link org.skyve.cockpit.Cockpit}).
 */
public class NotifyMe implements ServerSideAction<KitchenSink> {
	/** The notification's title. */
	public static final String TITLE = "Kitchen sink notification";

	/**
	 * Sends the notification, in a transaction of its own, then pushes it to the user's open pages.
	 *
	 * @param bean	The kitchen sink, which the action leaves as it is.
	 * @param webContext	Not used: the user notified is the thread's.
	 * @return	The kitchen sink.
	 */
	@Override
	public ServerSideActionResult<KitchenSink> execute(KitchenSink bean, WebContext webContext) {
		User user = CORE.getUser();
		NotificationBuilder notification = EXT.getCockpit().notify(user).title(TITLE).text("Sent by Notify Me");
		String contactId = user.getContactId();
		Contact contact = (contactId == null) ?
							null :
							CORE.getPersistence().retrieve(Contact.MODULE_NAME, Contact.DOCUMENT_NAME, contactId);
		if (contact != null) {
			notification.link(contact);
		}
		notification.send();
		return new ServerSideActionResult<>(bean);
	}
}
