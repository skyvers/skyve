package modules.admin.MessageAudit.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.admin.domain.MessageAudit;

/**
 * Searches with the criteria the auditor has entered.
 *
 * <p>It changes nothing: running it applies the criteria to the view's bean, and the search grid then refreshes, so
 * that its list model makes (and logs) the search. Reading in the grid's fetch, rather than here, logs one read for
 * each page the grid fetches.
 */
public class Search implements ServerSideAction<MessageAudit> {
	/**
	 * Returns the bean with its criteria applied.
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
