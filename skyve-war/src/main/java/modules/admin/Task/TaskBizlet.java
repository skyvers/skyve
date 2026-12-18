package modules.admin.Task;

import java.util.ArrayList;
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
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Namespace;
import modules.admin.domain.Task;

/**
 * Guards every save of a stored agent task, the first of decision 12's four validation points: the task's XML is
 * parsed once and validated against the customer's metadata with the rules of its namespace's store (P18: no Java
 * implementation, literal bizId, {@code confirmed="true"} or {@code surface}) and the policies of Java actions read
 * (P10, as a run checks it), each problem a message on the XML (an EL gate refusal keeps its {@code [rule] message}
 * form), through {@link StoredTasks#validate(org.skyve.metadata.customer.Customer, String, String, String, TaskStore, boolean)},
 * which types every expression in the EL gate's task mode and never evaluates one with the full expression language.
 * The row's name must be its XML's. The XML is validated in {@link #preSave}, before the document's own validation, as
 * what a save derives (the version, description and effect, which the document requires) comes from the parsed task.
 *
 * <p>A plain save never changes the namespace, sharing or target, and never writes a {@code system} row: only the
 * {@code Share} and {@code Override} actions do ({@link StoredDefinitions#checkPlainSave}); nor does an agent's plain
 * save change the module, name or XML of a row shared beyond its owner, or enable one again. A {@code system} row is
 * one per module and name in the customer, whoever owns it, and only an {@code admin.AgentAdministrator} writes or
 * deletes one. A save derives the version, description, effect and the state of a row that validated. A save that
 * only disables a row ({@link StoredDefinitions#isWithdrawal}) is neither validated nor derived, so that an invalid
 * row or an override can be withdrawn; an agent never withdraws an override ({@link StoredDefinitions#checkWithdrawal}).
 */
public class TaskBizlet extends Bizlet<Task> {
	/**
	 * Refuses what only the actions may change, validates the task's XML and derives the version, description, effect
	 * and state; for a withdrawal, only checks that a {@code system} row is withdrawn by a person who is an agent
	 * administrator.
	 *
	 * @param bean the task being saved
	 * @throws ValidationException when a plain save changes the namespace, sharing or target, writes a {@code system}
	 * 			row, or is an agent's change of the module, name or XML of a shared row or its enabling again; when an
	 * 			agent withdraws a {@code system} row; when a user who does not administer agent tasks writes a
	 * 			{@code system} row; or with each problem of the task's XML
	 */
	@Override
	public void preSave(Task bean) throws Exception {
		User user = CORE.getUser();
		boolean withdrawal = StoredDefinitions.isWithdrawal(bean);
		if (withdrawal) {
			StoredDefinitions.checkWithdrawal(bean, user);
		}
		else {
			StoredDefinitions.checkPlainSave(bean, user);
		}
		boolean system = Namespace.system.equals(bean.getNamespace());
		if (system && (! StoredDefinitionStore.isAdministrator(user))) {
			throw new ValidationException(new Message(StoredDefinition.namespacePropertyName, Util.nullSafeI18n("admin.storedDefinition.systemByAdministrator")));
		}
		if (withdrawal) {
			StoredDefinitions.undoDerived(bean, Task.effectPropertyName);
			return;
		}
		String module = bean.getModule();
		String name = bean.getName();
		String xml = bean.getXml();
		if ((module == null) || (name == null) || (xml == null)) {
			// required, which the document's own validation reports
			StoredDefinitions.derive(bean, null);
			return;
		}
		Validated validated = StoredTasks.validate(user.getCustomer(), module, name, xml, system ? TaskStore.system : TaskStore.saved, true);
		List<TaskProblem> problems = validated.problems();
		TaskMetaData task = validated.task();
		if ((task == null) || (! problems.isEmpty())) {
			List<Message> messages = new ArrayList<>(problems.size());
			for (TaskProblem problem : problems) {
				// a Message is markup and the line echoes the author's expressions and the parser's text
				messages.add(new Message(StoredDefinition.xmlPropertyName, Objects.requireNonNull(OWASP.escapeHtml(StoredTasks.line(problem)))));
			}
			throw new ValidationException(messages);
		}
		StoredDefinitions.derive(bean, task.getDescription());
		bean.setEffect(Task.Effect.fromCode(task.getEffect().name()));
	}

	/**
	 * Refuses a second {@code system} row of the task's module and name in the customer; a withdrawal never makes one.
	 *
	 * @param bean the task being saved
	 * @param e the messages, added to
	 */
	@Override
	public void validate(Task bean, ValidationException e) throws Exception {
		if (! StoredDefinitions.isWithdrawal(bean)) {
			StoredDefinitions.checkOneSystemRow(bean, StoredTasks.TASK_DOCUMENT_NAME, e);
		}
	}

	/**
	 * Refuses the delete of a {@code system} row by a user who does not administer agent tasks.
	 *
	 * @param bean the task being deleted
	 * @throws ValidationException when the delete is refused
	 */
	@Override
	public void preDelete(Task bean) throws Exception {
		StoredDefinitions.checkDelete(bean, CORE.getUser());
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
	 * Gives whom the task may be shared with, as its sharing says, for {@code sharedWith}: at most
	 * {@value StoredDefinitions#MAX_SHARE_TARGETS} whose names contain its {@code shareSearch}, the task's own target among
	 * them ({@link StoredDefinitions#shareTargets}).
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

	/**
	 * Clears whom the task is shared with, and the search that narrows the choices, when its sharing changes in the view,
	 * as a target of one kind of sharing is no target of another (Share would refuse it, and SmartClient would show it as
	 * its raw code beside the new choices), and a search typed for one kind names nothing of another. A change of the
	 * search leaves whom it is shared with, which stays among the choices.
	 *
	 * @param source the binding that changed
	 * @param bean the task
	 * @param webContext the web context
	 */
	@Override
	public void preRerender(String source, Task bean, WebContext webContext) throws Exception {
		if (StoredDefinition.sharingPropertyName.equals(source)) {
			bean.setSharedWith(null);
			bean.setShareSearch(null);
		}
		super.preRerender(source, bean, webContext);
	}
}
