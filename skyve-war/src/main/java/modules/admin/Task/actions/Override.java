package modules.admin.Task.actions;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.StoredDefinitionStore;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.SecurityUtil;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Namespace;
import modules.admin.domain.StoredDefinition.Sharing;
import modules.admin.domain.Task;

/**
 * Makes the task the customer's {@code system} override of the file task of its module and name, which every user of
 * the customer then runs in place of the file (the resolver's order: an enabled {@code system} row, then the file). An
 * empty definition starts as the file's. The row records the digest of the file task it overrides, so that the startup
 * check can tell the administrators when the file changes under it; overriding again marks the file's change reviewed.
 *
 * <p>Only an {@code admin.AgentAdministrator} overrides, only a file task can be overridden, a {@code system} row is
 * never shared, and an agent's call of this action is held for a person (review M11).
 */
public class Override implements ServerSideAction<Task> {
	/**
	 * Checks the override and saves the task as the {@code system} row.
	 *
	 * @param bean the task
	 * @param webContext the web context
	 * @return the saved {@code system} row
	 * @throws ValidationException when the user does not administer agent tasks, the module or name is missing, there is
	 * 			no such file task, or the task does not validate as a {@code system} task
	 */
	@java.lang.Override
	public ServerSideActionResult<Task> execute(Task bean, WebContext webContext) throws Exception {
		User user = CORE.getUser();
		if (! StoredDefinitionStore.isAdministrator(user)) {
			throw new ValidationException(new Message(Util.nullSafeI18n("admin.storedDefinition.systemByAdministrator")));
		}
		String moduleName = bean.getModule();
		String name = bean.getName();
		if ((moduleName == null) || (name == null)) {
			throw new ValidationException(new Message(new String[] {StoredDefinition.modulePropertyName, StoredDefinition.namePropertyName},
														Util.nullSafeI18n("admin.storedDefinition.overrideWhich")));
		}
		Customer customer = user.getCustomer();
		Module module = StoredTasks.findModule(customer, moduleName);
		String file = (module == null) ? null : StoredTasks.fileText(customer, module, name);
		if (file == null) {
			throw new ValidationException(new Message(StoredDefinition.namePropertyName,
														Util.nullSafeI18n("admin.storedDefinition.overrideNoFile", OWASP.escapeHtml(moduleName + '.' + name))));
		}
		String xml = bean.getXml();
		if ((xml == null) || xml.isBlank()) {
			bean.setXml(file);
		}
		bean.setNamespace(Namespace.system);
		bean.setSharing(Sharing.none);
		bean.setSharedWith(null);
		bean.setOverridesDigest(StoredTasks.digest(file));
		bean.setFileChangedTime(null);
		Task result = StoredDefinitions.saveByAction(bean);
		SecurityUtil.log("Agent Task Overridden",
							"Agent task " + moduleName + '.' + name + " (" + result.getBizId() + ") overrides the file task",
							false);
		return new ServerSideActionResult<>(result);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person confirms each override an agent asks for.
	 */
	@java.lang.Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
