package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

import org.skyve.agent.TaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
import org.skyve.impl.agent.DatabaseTaskCatalogue;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskOutput;
import org.skyve.impl.metadata.repository.task.TaskRole;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskNewStatement;
import org.skyve.impl.metadata.task.TaskOpenStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent task catalogue of file tasks: the tasks of the user's customer's modules, as the repository loads them
 * (a customer's file overriding the module's), each keyed {@code <module>.<Name>}. Other kinds of task can be added
 * behind {@link TaskCatalogue}; nothing that lists or runs a task assumes files only.
 *
 * <p>A task whose file the repository cannot read is listed as an {@link UnreadableTask}, logged at WARN, to a user who
 * can reach its module, so that one bad file neither breaks its module's other tasks nor is skipped silently: the
 * catalogue tools mark it invalid and say its file cannot be read (only the log says why), and a run refuses it.
 *
 * <p>A task is the user's to see when the user holds one of its roles (when it names any; a role is the task's
 * module's, or {@code <module>.<role>}) and can open, in the agent UX/UI, the document of its first {@code <new>} or
 * {@code <open>} ({@link AgentDiscovery#canOpen}, the rule {@code open} applies). A task with neither (a Java task)
 * is the user's to see when the user can reach the task's module. A first document that does not exist is one the
 * user cannot open, so a task that names one is listed to no one; the validator refuses it at build time.
 *
 * <p>A task's title is its name with its camel case split ({@link Binder#toTitleCase}), as Skyve makes display names,
 * since a task file has no title; its summary is the first sentence of its description.
 *
 * <p>Threading: thread-safe; it keeps no state and reads the repository on each call.
 */
final class FileTaskCatalogue implements TaskCatalogue {
	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(FileTaskCatalogue.class);

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Complexity: O(t) time, where t is the number of tasks of the customer's modules (in {@code module}
	 * 			only, when given), each read from the repository's cache.
	 */
	@Override
	public @Nonnull List<TaskEntry> search(@Nonnull User user,
											@Nullable String text,
											@Nullable String module,
											@Nullable TaskEffect effect) {
		Customer customer = user.getCustomer();
		String lowerText = (text == null) ? null : text.toLowerCase(Locale.ROOT);
		List<TaskEntry> result = new ArrayList<>();
		for (TaskEntry entry : entries(user, module)) {
			if (isListed(user, customer.getModule(entry.module()), entry.task(), effect) &&
					((lowerText == null) || matches(entry, lowerText))) {
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * Indicates whether a search lists a task: its effect is at most the one asked for, and the user may see it.
	 *
	 * @param user the user; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param effect the most effect asked for, or {@code null} for any
	 * @return {@code true} if it does
	 */
	static boolean isListed(@Nonnull User user, @Nonnull Module module, @Nonnull TaskMetaData task, @Nullable TaskEffect effect) {
		return ((effect == null) || (task.getEffect().compareTo(effect) <= 0)) && isVisible(user, module, task);
	}

	/**
	 * Indicates whether a task's title or description contains some text, ignoring case.
	 *
	 * @param entry the task; never {@code null}
	 * @param lowerText the text, in lower case; never {@code null}
	 * @return {@code true} if it does
	 */
	static boolean matches(@Nonnull TaskEntry entry, @Nonnull String lowerText) {
		return entry.title().toLowerCase(Locale.ROOT).contains(lowerText) ||
				entry.task().getDescription().toLowerCase(Locale.ROOT).contains(lowerText);
	}

	/**
	 * Lists the file tasks of the user's customer's modules (of one module, when given), in the repository's order,
	 * whether or not the user may see them: the whole catalogue replaces each by the customer's override, if any,
	 * before it applies the visibility.
	 *
	 * <p>Complexity: O(t) time in the tasks of the modules, each read from the repository's cache.
	 *
	 * @param user the user; never {@code null}
	 * @param module the module, or {@code null} for every module
	 * @return the entries; never {@code null}
	 */
	static @Nonnull List<TaskEntry> entries(@Nonnull User user, @Nullable String module) {
		Customer customer = user.getCustomer();
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		List<TaskEntry> result = new ArrayList<>();
		for (Module candidate : customer.getModules()) {
			String moduleName = candidate.getName();
			if ((module == null) || module.equals(moduleName)) {
				for (String name : repository.getTaskNames(customer, candidate)) {
					TaskMetaData task = task(repository, customer, candidate, name);
					if (task != null) {
						result.add(entry(moduleName, task));
					}
				}
			}
		}
		return result;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The key is the module's name, a dot and the task's name; anything else is no task.
	 */
	@Override
	public @Nullable TaskEntry find(@Nonnull User user, @Nonnull String key) {
		int dot = key.indexOf('.');
		if ((dot <= 0) || (dot == key.length() - 1) || (key.indexOf('.', dot + 1) >= 0)) {
			return null;
		}
		String moduleName = key.substring(0, dot);
		Customer customer = user.getCustomer();
		for (Module module : customer.getModules()) {
			if (module.getName().equals(moduleName)) {
				TaskMetaData task = task(ProvidedRepositoryFactory.getNullSafe(), customer, module, key.substring(dot + 1));
				return ((task != null) && isVisible(user, module, task)) ? entry(moduleName, task) : null;
			}
		}
		return null;
	}

	/**
	 * Returns a task of a module as the repository loads it, or an {@link UnreadableTask} for one whose file it cannot
	 * read, logged at WARN.
	 *
	 * @param repository the repository; never {@code null}
	 * @param customer the customer; never {@code null}
	 * @param module the module; never {@code null}
	 * @param name the task's name; never {@code null}
	 * @return the task, or {@code null} when the module has no task of the name
	 */
	private static @Nullable TaskMetaData task(@Nonnull ProvidedRepository repository,
												@Nonnull Customer customer,
												@Nonnull Module module,
												@Nonnull String name) {
		try {
			return repository.getTask(customer, module, name);
		}
		catch (MetaDataException e) {
			String error = String.valueOf(e.getMessage());
			LOGGER.warn("Agent task {}.{} cannot be read: {}", module.getName(), OWASP.sanitiseLog(name), OWASP.sanitiseLog(error));
			return new UnreadableTask(name);
		}
	}

	/**
	 * Makes the catalogue's entry of a file task.
	 *
	 * @param moduleName the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return the entry; never {@code null}
	 */
	static @Nonnull TaskEntry entry(@Nonnull String moduleName, @Nonnull TaskMetaData task) {
		String name = task.getName();
		return new TaskEntry(moduleName + '.' + name,
								moduleName,
								name,
								Binder.toTitleCase(name),
								DatabaseTaskCatalogue.summary(task.getDescription()),
								TaskStore.file,
								task.getEffect(),
								task.getConfirm(),
								task,
								null);
	}

	/**
	 * Indicates whether a task is the user's to see: the user holds one of its roles, when it names any, can open the
	 * document of every input and output bound to one (whose schema {@code describeTask} draws from its metadata), and
	 * can open the document of its first {@code <new>} or {@code <open>}, or, with neither, can reach its module. A
	 * bound document that does not exist is the validator's to report, so it hides nothing.
	 *
	 * @param user the user; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return {@code true} if the task is the user's to see
	 */
	static boolean isVisible(@Nonnull User user, @Nonnull Module module, @Nonnull TaskMetaData task) {
		return isVisible(user, module, task, false);
	}

	/**
	 * Indicates whether a task is the user's to see ({@link #isVisible(User, Module, TaskMetaData)}), where a first
	 * {@code <new>} or {@code <open>} document that does not exist may count as the module: a stored task that a
	 * deployment broke stays its users' to see, so that every run refuses it with the validator's problem (P17).
	 *
	 * @param user the user; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param missingSeen whether a first document that does not exist leaves the task to those who can reach its module
	 * 			rather than hiding it
	 * @return {@code true} if the task is the user's to see
	 */
	static boolean isVisible(@Nonnull User user, @Nonnull Module module, @Nonnull TaskMetaData task, boolean missingSeen) {
		String moduleName = module.getName();
		List<TaskRole> roles = task.getRoles();
		if ((! roles.isEmpty()) && roles.stream().noneMatch(role -> holds(user, moduleName, role.getName()))) {
			return false;
		}
		for (TaskInput input : task.getInputs()) {
			if (! canOpenBound(user, moduleName, input.getModule(), input.getDocument())) {
				return false;
			}
		}
		for (TaskOutput output : task.getOutputs()) {
			if (! canOpenBound(user, moduleName, output.getModule(), output.getDocument())) {
				return false;
			}
		}
		TaskStatements steps = task.getSteps();
		TaskStatement first = (steps == null) ? null : firstOpening(steps.getStatements());
		Document document = (first == null) ? null : document(user, moduleName, first);
		if (document != null) {
			return AgentDiscovery.canOpen(user, document);
		}
		// no <new> or <open>, or a first document that does not exist where that leaves the task to the module
		return ((first == null) || missingSeen) && user.getAccessibleModuleNames().contains(moduleName);
	}

	/**
	 * Returns the document a {@code <new>} or {@code <open>} names.
	 *
	 * @param user the user, whose customer's document it is; never {@code null}
	 * @param moduleName the task's module, for a statement that names no module; never {@code null}
	 * @param opening the {@code <new>} or {@code <open>}; never {@code null}
	 * @return the document, or {@code null} when it does not exist
	 */
	private static @Nullable Document document(@Nonnull User user, @Nonnull String moduleName, @Nonnull TaskStatement opening) {
		String documentModuleName;
		String documentName;
		if (opening instanceof TaskNewStatement newStatement) {
			documentModuleName = newStatement.getModule();
			documentName = newStatement.getDocument();
		}
		else {
			TaskOpenStatement open = (TaskOpenStatement) opening;
			documentModuleName = open.getModule();
			documentName = open.getDocument();
		}
		return document(user.getCustomer(), (documentModuleName == null) ? moduleName : documentModuleName, documentName);
	}

	/**
	 * Indicates whether a user can open the document an input or output is bound to.
	 *
	 * @param user the user; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param boundModuleName the bound document's module, or {@code null} for the task's
	 * @param boundDocumentName the bound document, or {@code null} for a typed input or output
	 * @return {@code true} for a typed one, a document that does not exist, or one the user can open
	 */
	private static boolean canOpenBound(@Nonnull User user,
										@Nonnull String moduleName,
										@Nullable String boundModuleName,
										@Nullable String boundDocumentName) {
		if (boundDocumentName == null) {
			return true;
		}
		Document document = document(user.getCustomer(), (boundModuleName == null) ? moduleName : boundModuleName, boundDocumentName);
		return (document == null) || AgentDiscovery.canOpen(user, document);
	}

	/**
	 * Indicates whether a user holds a task's role.
	 *
	 * @param user the user; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param role the role as the task names it: a role of the task's module, or {@code <module>.<role>}; never
	 * 			{@code null}
	 * @return {@code true} if the user holds it
	 */
	private static boolean holds(@Nonnull User user, @Nonnull String moduleName, @Nonnull String role) {
		int dot = role.indexOf('.');
		return (dot < 0) ? user.isInRole(moduleName, role) : user.isInRole(role.substring(0, dot), role.substring(dot + 1));
	}

	/**
	 * Returns the first {@code <new>} or {@code <open>} of some statements, depth first: into an {@code <if>}'s
	 * {@code then} and then its {@code else}, and into a {@code <forEach>}'s body.
	 *
	 * @param statements the statements; never {@code null}
	 * @return the statement, or {@code null} if there is none
	 */
	static @Nullable TaskStatement firstOpening(@Nonnull List<TaskStatement> statements) {
		for (TaskStatement statement : statements) {
			TaskStatement result = null;
			if ((statement instanceof TaskNewStatement) || (statement instanceof TaskOpenStatement)) {
				result = statement;
			}
			else if (statement instanceof TaskIfStatement ifStatement) {
				result = firstOpening(ifStatement.getThen().getStatements());
				TaskStatements otherwise = ifStatement.getElse();
				if ((result == null) && (otherwise != null)) {
					result = firstOpening(otherwise.getStatements());
				}
			}
			else if (statement instanceof TaskForEachStatement forEach) {
				result = firstOpening(forEach.getStatements());
			}
			if (result != null) {
				return result;
			}
		}
		return null;
	}

	/**
	 * Returns a document of a module, as the module refers to it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the module's name; never {@code null}
	 * @param documentName the document's name; never {@code null}
	 * @return the document, or {@code null} if the customer has no such module or the module no such document
	 */
	static @Nullable Document document(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull String documentName) {
		for (Module module : customer.getModules()) {
			if (module.getName().equals(moduleName)) {
				return module.getDocumentRefs().containsKey(documentName) ? module.getDocument(customer, documentName) : null;
			}
		}
		return null;
	}
}
