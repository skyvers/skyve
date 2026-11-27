package modules.kitchensink.KitchenSink.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.user.User;
import org.skyve.web.WebContext;

import modules.kitchensink.KitchenSinkInbox;
import modules.kitchensink.domain.KitchenSink;

/**
 * Breaks the signed-in user's kitchen sink inbox ({@link KitchenSinkInbox}), so that it fails as a faulty provider
 * would and the Inbox tab says its group could not be loaded, then tells the cockpit, which pushes to the user's open
 * pages. Clear My Inbox mends it. The failure is the user's own, so it breaks no other user's inbox.
 */
public class BreakInbox implements ServerSideAction<KitchenSink> {
	/**
	 * Breaks the user's inbox and tells the cockpit. The inbox is in memory, so the change is visible before the
	 * commit, and {@code inboxChanged} is called with none.
	 *
	 * @param bean	The kitchen sink, which the action leaves as it is.
	 * @param webContext	Not used: the user is the thread's.
	 * @return	The kitchen sink.
	 */
	@Override
	public ServerSideActionResult<KitchenSink> execute(KitchenSink bean, WebContext webContext) {
		User user = CORE.getUser();
		KitchenSinkInbox.INSTANCE.fail(user);

		EXT.getCockpit().inboxChanged(user);
		return new ServerSideActionResult<>(bean);
	}
}
