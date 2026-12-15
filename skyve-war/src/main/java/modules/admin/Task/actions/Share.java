package modules.admin.Task.actions;

import org.skyve.CORE;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.user.User;
import org.skyve.util.SecurityUtil;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.domain.Task;

/**
 * Shares a saved task as its sharing and target say (P16): with one user of the owner's data group or one group the
 * owner belongs to, by its owner or an agent administrator; with a role or the whole customer, by an agent
 * administrator only; or back to private. The task is saved, so it is validated as any save is.
 *
 * <p>Only this action changes a task's sharing, and an agent's call of it is held for a person (review M11).
 */
public class Share implements ServerSideAction<Task> {
	/**
	 * Checks the share and saves the task with it.
	 *
	 * @param bean the task, with the sharing and target asked for
	 * @param webContext the web context
	 * @return the saved task
	 * @throws org.skyve.domain.messages.ValidationException when P16 does not allow the share, or the task does not
	 * 			validate
	 */
	@java.lang.Override
	public ServerSideActionResult<Task> execute(Task bean, WebContext webContext) throws Exception {
		User user = CORE.getUser();
		StoredDefinitions.checkShare(bean, user);
		Task result = StoredDefinitions.saveByAction(bean);
		String sharedWith = result.getSharedWith();
		SecurityUtil.log("Agent Task Shared",
							"Agent task " + result.getModule() + '.' + result.getName() + " (" + result.getBizId() + ") shared as " +
								result.getSharing().toCode() + ((sharedWith == null) ? "" : " with " + sharedWith),
							false);
		return new ServerSideActionResult<>(result);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person confirms each share an agent asks for.
	 */
	@java.lang.Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
