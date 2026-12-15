package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

import org.skyve.agent.TaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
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
	/** The most characters of a task's summary, before {@code ...}. */
	static final int MAX_SUMMARY = 200;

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
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		String lowerText = (text == null) ? null : text.toLowerCase(Locale.ROOT);
		List<TaskEntry> result = new ArrayList<>();
		for (Module candidate : customer.getModules()) {
			if ((module == null) || module.equals(candidate.getName())) {
				addListed(repository, user, candidate, lowerText, effect, result);
			}
		}
		return result;
	}

	/**
	 * Adds a module's tasks that a search lists, in the repository's order.
	 *
	 * @param repository the repository; never {@code null}
	 * @param user the user; never {@code null}
	 * @param module the module; never {@code null}
	 * @param lowerText the text, in lower case, or {@code null} for any
	 * @param effect the most effect asked for, or {@code null} for any
	 * @param result the list to add to; never {@code null}
	 */
	private static void addListed(@Nonnull ProvidedRepository repository,
									@Nonnull User user,
									@Nonnull Module module,
									@Nullable String lowerText,
									@Nullable TaskEffect effect,
									@Nonnull List<TaskEntry> result) {
		Customer customer = user.getCustomer();
		String moduleName = module.getName();
		for (String name : repository.getTaskNames(customer, module)) {
			TaskMetaData task = task(repository, customer, module, name);
			if ((task != null) && isListed(user, module, task, effect)) {
				TaskEntry entry = entry(moduleName, task);
				if ((lowerText == null) || matches(entry, lowerText)) {
					result.add(entry);
				}
			}
		}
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
	private static boolean isListed(@Nonnull User user, @Nonnull Module module, @Nonnull TaskMetaData task, @Nullable TaskEffect effect) {
		return ((effect == null) || (task.getEffect().compareTo(effect) <= 0)) && isVisible(user, module, task);
	}

	/**
	 * Indicates whether a task's title or description contains some text, ignoring case.
	 *
	 * @param entry the task; never {@code null}
	 * @param lowerText the text, in lower case; never {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean matches(@Nonnull TaskEntry entry, @Nonnull String lowerText) {
		return entry.title().toLowerCase(Locale.ROOT).contains(lowerText) ||
				entry.task().getDescription().toLowerCase(Locale.ROOT).contains(lowerText);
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
								summary(task.getDescription()),
								TaskStore.file,
								task.getEffect(),
								task.getConfirm(),
								task,
								null);
	}

	/**
	 * Returns the summary of a description: its first sentence (up to the first full stop followed by white space, or
	 * all of it), its white space collapsed, and at most {@value #MAX_SUMMARY} characters.
	 *
	 * @param description the task's description; never {@code null}
	 * @return the summary; never {@code null}
	 */
	static @Nonnull String summary(@Nonnull String description) {
		String text = description.strip().replaceAll("\\s+", " ");
		int end = text.indexOf(". ");
		String result = (end < 0) ? text : text.substring(0, end + 1);
		return (result.length() > MAX_SUMMARY) ? result.substring(0, MAX_SUMMARY) + "..." : result;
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
		if (first == null) {
			return user.getAccessibleModuleNames().contains(moduleName);
		}
		String documentModuleName;
		String documentName;
		if (first instanceof TaskNewStatement newStatement) {
			documentModuleName = newStatement.getModule();
			documentName = newStatement.getDocument();
		}
		else {
			TaskOpenStatement open = (TaskOpenStatement) first;
			documentModuleName = open.getModule();
			documentName = open.getDocument();
		}
		Document document = document(user.getCustomer(), (documentModuleName == null) ? moduleName : documentModuleName, documentName);
		return (document != null) && AgentDiscovery.canOpen(user, document);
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
