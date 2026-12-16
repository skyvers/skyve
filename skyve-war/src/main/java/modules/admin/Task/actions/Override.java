package modules.admin.Task.actions;

import java.io.Serializable;
import java.util.Map;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.StoredDefinitionStore;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.util.XMLMetaData;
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
import jakarta.annotation.Nullable;
import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Namespace;
import modules.admin.domain.StoredDefinition.Sharing;
import modules.admin.domain.Task;

/**
 * Makes the task the customer's {@code system} override of the file task of its module and name, which every user of
 * the customer then runs in place of the file (the resolver's order: an enabled {@code system} row, then the file). An
 * empty definition starts as the file's, without its {@code surface}, which no stored task may declare: the override of
 * a surfaced task is still what its tool runs, as the tool is the file's. The row records the digest of the file task
 * it overrides, so that the startup check can tell the administrators when the file changes under it; overriding again
 * marks the file's change reviewed.
 *
 * <p>Overriding a user's saved task copies its module, name and definition into a new {@code system} row that the
 * administrator owns, and leaves the saved task as it was, its owner's: an override is never owned by a user who does
 * not administer agent tasks, who could otherwise change or delete what every user of the customer runs. A new task,
 * or an override overridden again, is saved in place.
 *
 * <p>Only an {@code admin.AgentAdministrator} overrides, only a file task can be overridden, a {@code system} row is
 * never shared, and an agent's call of this action is held for a person (review M11).
 */
public class Override implements ServerSideAction<Task> {
	/**
	 * Checks the override and saves the task, or for a saved task a copy of it, as the {@code system} row.
	 *
	 * @param bean the task
	 * @param webContext the web context
	 * @return the saved {@code system} row, which is a new row when the task was a saved one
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
		Task override = bean;
		if (bean.isPersisted() && (! Namespace.system.equals(storedNamespace(bean)))) {
			override = Task.newInstance();
			override.setModule(moduleName);
			override.setName(name);
			override.setXml(xml);
		}
		if ((xml == null) || xml.isBlank()) {
			override.setXml(withoutSurface(file));
		}
		override.setNamespace(Namespace.system);
		override.setSharing(Sharing.none);
		override.setSharedWith(null);
		override.setOverridesDigest(StoredTasks.digest(file));
		override.setFileChangedTime(null);
		Task result = StoredDefinitions.saveByAction(override);
		SecurityUtil.log("Agent Task Overridden",
							"Agent task " + moduleName + '.' + name + " (" + result.getBizId() + ") overrides the file task",
							false);
		return new ServerSideActionResult<>(result);
	}

	/**
	 * Returns a file task's text as an override starts from it: the file's, without its {@code surface} (a stored task
	 * may not declare one; the file's tool runs the override all the same). A file that does not surface the task is
	 * returned as it is.
	 *
	 * @param file the file task's text, as {@link StoredTasks#fileText} marshals it; never {@code null}
	 * @return the text to start the override from; never {@code null}
	 */
	static @Nonnull String withoutSurface(@Nonnull String file) {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(file);
		if (task.getSurface() == null) {
			return file;
		}
		task.setSurface(null);
		return XMLMetaData.marshalTask(task, false);
	}

	/**
	 * Returns a stored task's namespace as stored, before any change in the conversation.
	 *
	 * @param bean the task, which is persisted; never {@code null}
	 * @return the namespace, or {@code null} when the row has none
	 */
	private static @Nullable Namespace storedNamespace(@Nonnull Task bean) {
		Map<String, Serializable> original = bean.originalValues();
		return original.containsKey(StoredDefinition.namespacePropertyName) ?
				(Namespace) original.get(StoredDefinition.namespacePropertyName) :
				bean.getNamespace();
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person confirms each override an agent asks for.
	 */
	@java.lang.Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
