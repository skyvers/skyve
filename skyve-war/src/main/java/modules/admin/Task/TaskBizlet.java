package modules.admin.Task;

import java.util.List;
import java.util.Objects;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.StoredDefinitionStore;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.impl.agent.StoredTasks.Validated;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Namespace;
import modules.admin.domain.Task;

/**
 * Guards every save of a stored agent task, the first of decision 12's four validation points: the task's XML is
 * parsed and validated against the customer's metadata with the rules of its namespace's store (P18: no Java
 * implementation, literal bizId, {@code confirmed="true"} or {@code surface}), each problem a message on the XML (an
 * EL gate refusal keeps its {@code [rule] message} form), through {@link StoredTasks#validate}, which types every
 * expression in the EL gate's task mode and never evaluates one with the full expression language. The row's name
 * must be its XML's.
 *
 * <p>A plain save never changes the namespace, sharing or target, and never writes a {@code system} row: only the
 * {@code Share} and {@code Override} actions do ({@link StoredDefinitions#checkPlainSave}). A {@code system} row is
 * one per module and name in the customer, whoever owns it, and only an {@code admin.AgentAdministrator} writes one.
 * A save derives the version, description, effect and the state of a row that validated.
 */
public class TaskBizlet extends Bizlet<Task> {
	/**
	 * Refuses what only the actions may change, and derives the version, description, effect and state.
	 *
	 * @param bean the task being saved
	 * @throws ValidationException when a plain save changes the namespace, sharing or target, or writes a
	 * 			{@code system} row, or when a user who does not administer agent tasks writes a {@code system} row
	 */
	@Override
	public void preSave(Task bean) throws Exception {
		StoredDefinitions.checkPlainSave(bean);
		if (Namespace.system.equals(bean.getNamespace()) && (! StoredDefinitionStore.isAdministrator(CORE.getUser()))) {
			throw new ValidationException(new Message(StoredDefinition.namespacePropertyName, Util.nullSafeI18n("admin.storedDefinition.systemByAdministrator")));
		}
		String xml = bean.getXml();
		TaskMetaData task = null;
		if (xml != null) {
			try {
				task = StoredTasks.parse(xml);
			}
			catch (@SuppressWarnings("unused") MetaDataException e) {
				// validate() refuses it, with what the parser said
			}
		}
		StoredDefinitions.derive(bean, (task == null) ? null : task.getDescription());
		if (task != null) {
			bean.setEffect(Task.Effect.fromCode(task.getEffect().name()));
		}
	}

	/**
	 * Validates the task's XML against the customer's metadata with the rules of its namespace's store, each problem a
	 * message bound to the XML, and refuses a second {@code system} row of its module and name in the customer.
	 *
	 * @param bean the task being saved
	 * @param e the messages, added to
	 */
	@Override
	public void validate(Task bean, ValidationException e) throws Exception {
		String module = bean.getModule();
		String name = bean.getName();
		String xml = bean.getXml();
		if ((module == null) || (name == null) || (xml == null)) {
			// required, which the document's own validation reports
			return;
		}
		TaskStore store = Namespace.system.equals(bean.getNamespace()) ? TaskStore.system : TaskStore.saved;
		Validated validated = StoredTasks.validate(CORE.getCustomer(), module, name, xml, store);
		List<Message> messages = e.getMessages();
		for (TaskProblem problem : validated.problems()) {
			// a Message is markup and the line echoes the author's expressions and the parser's text
			messages.add(new Message(StoredDefinition.xmlPropertyName, Objects.requireNonNull(OWASP.escapeHtml(StoredTasks.line(problem)))));
		}
		StoredDefinitions.checkOneSystemRow(bean, StoredTasks.TASK_DOCUMENT_NAME, e);
	}

	/**
	 * Gives the customer's modules for {@code module}.
	 *
	 * @param attributeName the attribute
	 * @return the values
	 */
	@Override
	public List<DomainValue> getVariantDomainValues(String attributeName) throws Exception {
		if (StoredDefinition.modulePropertyName.equals(attributeName)) {
			return StoredDefinitions.modules(CORE.getCustomer());
		}
		return super.getVariantDomainValues(attributeName);
	}

	/**
	 * Gives whom the task may be shared with, as its sharing says, for {@code sharedWith}.
	 *
	 * @param attributeName the attribute
	 * @param bean the task
	 * @return the values
	 */
	@Override
	public List<DomainValue> getDynamicDomainValues(String attributeName, Task bean) throws Exception {
		if (StoredDefinition.sharedWithPropertyName.equals(attributeName)) {
			User user = CORE.getUser();
			return StoredDefinitions.shareTargets(bean, user);
		}
		return super.getDynamicDomainValues(attributeName, bean);
	}
}
