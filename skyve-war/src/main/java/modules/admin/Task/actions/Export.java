package modules.admin.Task.actions;

import org.skyve.CORE;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.StoredDefinitionFiles;
import org.skyve.impl.agent.StoredDefinitionStore;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.metadata.controller.Download;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.user.User;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import modules.admin.domain.Task;

/**
 * Downloads every stored task of the customer, of both namespaces, enabled or not, as the XML files a module's
 * {@code tasks} folder holds ({@link StoredDefinitionFiles}), for the {@code validateStoredDefinitions} Maven goal to
 * validate against the next version of the project's metadata before an upgrade reaches the site.
 *
 * <p>Only an {@code admin.AgentAdministrator} exports.
 */
public class Export extends DownloadAction<Task> {
	/**
	 * Refuses a user who does not administer agent tasks.
	 *
	 * @param bean the task the action was run from
	 * @param webContext the web context
	 * @throws ValidationException when the user does not administer agent tasks
	 */
	@java.lang.Override
	public void prepare(Task bean, WebContext webContext) {
		if (! StoredDefinitionStore.isAdministrator(CORE.getUser())) {
			throw new ValidationException(new Message(Util.nullSafeI18n("admin.storedDefinition.exportByAdministrator")));
		}
	}

	/**
	 * Returns the export: {@code <customer>-tasks.zip}.
	 *
	 * @param bean the task the action was run from
	 * @param webContext the web context
	 * @return the zip
	 */
	@java.lang.Override
	public Download download(Task bean, WebContext webContext) {
		User user = CORE.getUser();
		String customerName = user.getCustomer().getName();
		byte[] zip = StoredDefinitionFiles.export(customerName, StoredDefinitionStore.all(StoredTasks.TASK_DOCUMENT_NAME));
		return new Download(customerName + '-' + StoredDefinitionFiles.TASKS_FOLDER + ".zip", zip, MimeType.zip);
	}
}
