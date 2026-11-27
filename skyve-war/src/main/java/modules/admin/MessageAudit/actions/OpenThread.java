package modules.admin.MessageAudit.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.admin.domain.MessageAudit;

/**
 * Opens the thread whose id the auditor has entered.
 *
 * <p>It changes nothing: running it applies the thread id to the view's bean, and the thread grid then refreshes, so
 * that its list model opens (and logs) the thread.
 */
public class OpenThread implements ServerSideAction<MessageAudit> {
	/**
	 * Returns the bean with its thread id applied.
	 *
	 * @param bean	The auditor's criteria.
	 * @param webContext	The web context.
	 * @return	A result holding {@code bean}.
	 */
	@Override
	public ServerSideActionResult<MessageAudit> execute(MessageAudit bean, WebContext webContext) {
		return new ServerSideActionResult<>(bean);
	}
}
