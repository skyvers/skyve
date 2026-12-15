package org.skyve.impl.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.regex.Pattern;

import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What every holder of a stored agent task shares: the names of the {@code admin.StoredDefinition} document's
 * attributes and values, and the one validation of a stored task's XML (P18's rules for its store) that its save
 * ({@code admin.TaskBizlet}), the startup check ({@link StoredDefinitionCheckJob}), the build
 * ({@code validateStoredDefinitions}) and the catalogue use, so that the four validation points agree (decision 12).
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class StoredTasks {
	/** The abstract mapped base of every stored definition: {@code admin.StoredDefinition}. */
	public static final String STORED_DEFINITION_DOCUMENT_NAME = "StoredDefinition";
	/** The document of stored agent tasks: {@code admin.Task}. */
	public static final String TASK_DOCUMENT_NAME = "Task";
	/** The role that administers the customer's stored tasks: {@code admin.AgentAdministrator}. */
	public static final String AGENT_ADMINISTRATOR_ROLE_NAME = "AgentAdministrator";

	/** The attribute {@value}: {@link #SAVED} or {@link #SYSTEM}. */
	public static final String NAMESPACE = "namespace";
	/** The attribute {@value}: the definition's module. */
	public static final String MODULE = "module";
	/** The attribute {@value}: the definition's name, which its XML's equals. */
	public static final String NAME = "name";
	/** The attribute {@value}: the definition's XML. */
	public static final String XML = "xml";
	/** The attribute {@value}: the definition's version, bumped when its XML changes. */
	public static final String VERSION = "version";
	/** The attribute {@value}: the XML's description, derived. */
	public static final String DESCRIPTION = "description";
	/** The attribute {@value}: whether the definition is in use. */
	public static final String ENABLED = "enabled";
	/** The attribute {@value}: who else may use a saved definition. */
	public static final String SHARING = "sharing";
	/** The attribute {@value}: the user, group or role a definition is shared with. */
	public static final String SHARED_WITH = "sharedWith";
	/** The attribute {@value}: {@link #VALID} or {@link #INVALID}. */
	public static final String STATE = "state";
	/** The attribute {@value}: the problems the startup check found, one a line. */
	public static final String ERRORS = "errors";
	/** The attribute {@value}: when the state and errors were found. */
	public static final String VALIDATED_TIME = "validatedTime";
	/** The attribute {@value}: the SHA-256 of the errors (of the empty text for none). */
	public static final String ERRORS_DIGEST = "errorsDigest";
	/** The attribute {@value}: a {@code system} row's SHA-256 of the file definition it was made from. */
	public static final String OVERRIDES_DIGEST = "overridesDigest";
	/** The attribute {@value}: when the startup check found the file definition changed since the override. */
	public static final String FILE_CHANGED_TIME = "fileChangedTime";
	/** The attribute {@value} of {@code admin.Task} only: the effect its XML declares. */
	public static final String EFFECT = "effect";

	/** The namespace of a user's saved definition. */
	public static final String SAVED = "saved";
	/** The namespace of an administrator's override of a file definition. */
	public static final String SYSTEM = "system";
	/** Sharing with no one. */
	public static final String PRIVATE = "private";
	/** Sharing with one user, whose bizId {@link #SHARED_WITH} holds. */
	public static final String USER = "user";
	/** Sharing with one group, whose bizId {@link #SHARED_WITH} holds. */
	public static final String GROUP = "group";
	/** Sharing with one role, which {@link #SHARED_WITH} names {@code <module>.<role>}. */
	public static final String ROLE = "role";
	/** Sharing with the whole customer. */
	public static final String CUSTOMER = "customer";
	/** The state of a definition that validated. */
	public static final String VALID = "valid";
	/** The state of a definition that did not validate. */
	public static final String INVALID = "invalid";

	/** The code of the problem of a row whose {@code name} is not its XML's. */
	public static final String NAME_PROBLEM = "name";
	/** The path of a problem of the task as a whole, as the validator writes it. */
	private static final String TASK_PATH = "task";

	/**
	 * A stored task's name: a letter, then letters, digits and underscores, so that it is one segment of a task's key
	 * ({@code <module>.<Name>}), of a {@code call} and of an exported file's path.
	 */
	private static final Pattern NAME_PATTERN = Pattern.compile("[A-Za-z]\\w*");

	/** How the XML parser's message starts, before the XML it echoes. */
	private static final String UNMARSHAL_PREFIX = "Could not unmarshal task xml ";

	/**
	 * The most characters a stored task's XML may have: a task of steps is a few thousand, and a row's XML is read and
	 * parsed by every catalogue search that does not have it parsed already.
	 */
	public static final int MAX_XML_LENGTH = 65_536;

	/** What starts a document type declaration, which a task never needs and which could declare entities. */
	private static final String DOCTYPE = "<!DOCTYPE";

	/**
	 * Prevents instances: the helpers are static.
	 */
	private StoredTasks() {
		// static
	}

	/**
	 * A stored task's XML, parsed and validated.
	 *
	 * @param task the task, or {@code null} when the XML cannot be parsed
	 * @param problems every problem found; never {@code null}, and empty for a task that is valid
	 */
	public record Validated(@Nullable TaskMetaData task, @Nonnull List<TaskProblem> problems) {
		// a value
	}

	/**
	 * Parses a stored task's XML and validates it against a customer's metadata with the rules of its store (P18),
	 * as every validation point does: the module must be the customer's, the row's name a letter then letters, digits
	 * and underscores, the XML must be valid against
	 * {@code task.xsd}, its {@code name} must be the row's, and {@link TaskValidator#validate} must find nothing. Its
	 * expressions are typed by the EL gate's task mode, never evaluated with the full expression language. The policies
	 * of Java actions are not read, as the build goal, which calls this, cannot instantiate them
	 * ({@link #validate(Customer, String, String, String, TaskStore, boolean)}).
	 *
	 * @param customer the customer whose metadata (with its overrides) the task is checked against; never {@code null}
	 * @param moduleName the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param xml the row's XML; never {@code null}
	 * @param store {@link TaskStore#saved} or {@link TaskStore#system}; never {@code null}
	 * @return the task and its problems; never {@code null}
	 */
	public static @Nonnull Validated validate(@Nonnull Customer customer,
												@Nonnull String moduleName,
												@Nonnull String name,
												@Nonnull String xml,
												@Nonnull TaskStore store) {
		return validate(customer, moduleName, name, xml, store, false);
	}

	/**
	 * Validates a stored task as {@link #validate(Customer, String, String, String, TaskStore)} does and, with
	 * {@code javaActions}, then as a run checks it (P10): for a task of steps that validates, the problems of its scan
	 * with the policies of Java actions read ({@link #javaActionProblems}), so that a save and the startup check refuse
	 * a task whose steps reach a human Java action without declaring it, as every run would.
	 *
	 * @param customer the customer whose metadata (with its overrides) the task is checked against; never {@code null}
	 * @param moduleName the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param xml the row's XML; never {@code null}
	 * @param store {@link TaskStore#saved} or {@link TaskStore#system}; never {@code null}
	 * @param javaActions {@code true} to read the policies of Java actions, which instantiates them (at a save and in
	 * 			the startup check); {@code false} where their classes may not be loaded (the build goal)
	 * @return the task and its problems; never {@code null}
	 */
	public static @Nonnull Validated validate(@Nonnull Customer customer,
												@Nonnull String moduleName,
												@Nonnull String name,
												@Nonnull String xml,
												@Nonnull TaskStore store,
												boolean javaActions) {
		List<TaskProblem> problems = new ArrayList<>();
		Module module = findModule(customer, moduleName);
		if (module == null) {
			problems.add(new TaskProblem(TASK_PATH, TaskProblem.MODULE, "Customer " + customer.getName() + " has no module " + moduleName));
		}
		if (! NAME_PATTERN.matcher(name).matches()) {
			problems.add(new TaskProblem(TASK_PATH + "@name", NAME_PROBLEM, "A stored task's name is a letter then letters, digits and underscores, not " + name));
		}
		TaskMetaData task;
		try {
			task = parse(xml);
		}
		catch (MetaDataException e) {
			problems.add(new TaskProblem(TASK_PATH, TaskProblem.LOAD, parseProblem(e, xml)));
			return new Validated(null, problems);
		}
		String taskName = task.getName();
		if (! name.equals(taskName)) {
			problems.add(new TaskProblem(TASK_PATH + "@name", NAME_PROBLEM, "The task's name is " + taskName + ", not " + name));
		}
		if (module != null) {
			problems.addAll(TaskValidator.validate(customer, module, task, store));
			if (javaActions && problems.isEmpty() && (task.getSteps() != null)) {
				problems.addAll(javaActionProblems(task, TaskValidator.scan(customer, module, task, true)));
			}
		}
		return new Validated(task, problems);
	}

	/**
	 * Finds the problems that reading Java actions' policies adds to a task of steps that validates, as the
	 * validator's own effect and confirm rules would find them (the validator reads only metadata actions; the confirm
	 * texts a stored task meets are the views', which it reads already): an effect beyond the declared one, and an
	 * effect of deletes or more in a task not confirmed {@code human} (a hold always raises the effect so far: a human
	 * action's to external). The one rule of a run, a save and the startup check.
	 *
	 * @param task the task, which has steps; never {@code null}
	 * @param scan its scan with Java actions' policies read; never {@code null}
	 * @return the problems; never {@code null}
	 */
	public static @Nonnull List<TaskProblem> javaActionProblems(@Nonnull TaskMetaData task, @Nonnull TaskScan scan) {
		List<TaskProblem> result = new ArrayList<>(2);
		TaskEffect declared = task.getEffect();
		TaskEffect derived = scan.effect();
		boolean beyond = declared.compareTo(derived) < 0;
		if (beyond) {
			result.add(new TaskProblem(TASK_PATH + "@effect",
										TaskProblem.EFFECT,
										"The steps can have the effect " + derived + " through the policy of a Java action, more than the declared " + declared));
		}
		TaskEffect effect = beyond ? derived : declared;
		if ((task.getConfirm() != TaskConfirm.human) && (effect.compareTo(TaskEffect.deletes) >= 0)) {
			result.add(new TaskProblem(TASK_PATH + "@confirm",
										TaskProblem.CONFIRM,
										"A task whose effect is " + effect + " through the policy of a Java action needs confirm=\"human\""));
		}
		return result;
	}

	/**
	 * Parses a stored task's XML, validated against {@code task.xsd}, refusing first what {@link #refusal} refuses.
	 *
	 * @param xml the XML; never {@code null}
	 * @return the task; never {@code null}
	 * @throws MetaDataException when the XML is refused, not well formed or not valid against {@code task.xsd}
	 */
	public static @Nonnull TaskMetaData parse(@Nonnull String xml) {
		String refusal = refusal(xml);
		if (refusal != null) {
			throw new MetaDataException(refusal);
		}
		return XMLMetaData.unmarshalTaskString(xml);
	}

	/**
	 * Returns why a stored task's XML is refused before it is parsed: it is longer than {@value #MAX_XML_LENGTH}
	 * characters, or it declares a document type (a task never needs one, and one can declare entities, which the
	 * parser's secure processing limits but which nothing else in a task uses).
	 *
	 * @param xml the XML; never {@code null}
	 * @return the refusal, or {@code null} when the XML may be parsed
	 */
	public static @Nullable String refusal(@Nonnull String xml) {
		int length = xml.length();
		if (length > MAX_XML_LENGTH) {
			return "The XML is " + length + " characters, more than the " + MAX_XML_LENGTH + " a stored task may have";
		}
		if (xml.contains(DOCTYPE)) {
			return "The XML declares a document type, which a stored task may not";
		}
		return null;
	}

	/**
	 * Returns what the parser said of XML it could not parse, without the XML, which the parser's message echoes:
	 * each schema problem with its line and column, or the cause's message for XML that is not well formed.
	 *
	 * @param e the parser's exception; never {@code null}
	 * @param xml the XML it was given; never {@code null}
	 * @return the problem; never {@code null}
	 */
	public static @Nonnull String parseProblem(@Nonnull MetaDataException e, @Nonnull String xml) {
		String refusal = refusal(xml);
		if (refusal != null) {
			return refusal;
		}
		String message = String.valueOf(e.getMessage());
		String echo = UNMARSHAL_PREFIX + xml + ": ";
		if (message.startsWith(echo)) {
			return "The XML is not valid against task.xsd: " + message.substring(echo.length());
		}
		// not well formed: the deepest cause's message, which a parser does not fill with the document
		String reason = null;
		for (Throwable cause = e.getCause(); cause != null; cause = cause.getCause()) {
			String causeMessage = cause.getMessage();
			if (causeMessage != null) {
				reason = causeMessage;
			}
		}
		return "The XML cannot be read: " + ((reason == null) ? "it is not well formed" : reason);
	}

	/**
	 * Returns a module of a customer by name.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the module's name; never {@code null}
	 * @return the module, or {@code null} when the customer has none of the name
	 */
	public static @Nullable Module findModule(@Nonnull Customer customer, @Nonnull String moduleName) {
		for (Module module : customer.getModules()) {
			if (module.getName().equals(moduleName)) {
				return module;
			}
		}
		return null;
	}

	/**
	 * Indicates whether a customer's admin module has a stored definition document: a customer whose own copy of
	 * {@code admin.xml} does not list it has no stored definitions of that kind.
	 *
	 * @param customer the customer; never {@code null}
	 * @param documentName the document, such as {@value #TASK_DOCUMENT_NAME}; never {@code null}
	 * @return {@code true} if it has
	 */
	public static boolean hasDocument(@Nonnull Customer customer, @Nonnull String documentName) {
		Module admin = findModule(customer, AppConstants.ADMIN_MODULE_NAME);
		return (admin != null) && admin.getDocumentRefs().containsKey(documentName);
	}

	/**
	 * Returns the problems as the {@link #ERRORS} column, a refusal or the build lists them: one a line, each its path,
	 * its code and its message (an EL gate refusal's message keeps its {@code [rule] message} form).
	 *
	 * @param problems the problems; never {@code null}
	 * @return the lines, joined by new lines; empty for no problems; never {@code null}
	 */
	public static @Nonnull String errorLines(@Nonnull List<TaskProblem> problems) {
		StringBuilder result = new StringBuilder(problems.size() * 80);
		for (TaskProblem problem : problems) {
			if (! result.isEmpty()) {
				result.append('\n');
			}
			result.append(line(problem));
		}
		return result.toString();
	}

	/**
	 * Returns one problem as a line: {@code <path> (<code>): <message>}.
	 *
	 * @param problem the problem; never {@code null}
	 * @return the line; never {@code null}
	 */
	public static @Nonnull String line(@Nonnull TaskProblem problem) {
		return problem.path() + " (" + problem.code() + "): " + problem.message();
	}

	/**
	 * Returns the SHA-256 of a text, in lower case hexadecimal.
	 *
	 * @param text the text; never {@code null}
	 * @return the 64 characters; never {@code null}
	 */
	public static @Nonnull String digest(@Nonnull String text) {
		try {
			MessageDigest sha = MessageDigest.getInstance("SHA-256");
			return HexFormat.of().formatHex(sha.digest(text.getBytes(StandardCharsets.UTF_8)));
		}
		catch (NoSuchAlgorithmException e) {
			throw new IllegalStateException("Every Java platform has SHA-256", e);
		}
	}

	/**
	 * Returns the text of a file task as the repository loads it for a customer (the customer's file, else the
	 * module's), marshalled from its model so that a change of layout or comments alone is not a change: what an
	 * override is made from, and whose {@link #digest} it keeps in {@link #OVERRIDES_DIGEST}.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param name the task's name; never {@code null}
	 * @return the text, or {@code null} when the customer's module has no task file of the name
	 * @throws MetaDataException when the file cannot be read
	 */
	public static @Nullable String fileText(@Nonnull Customer customer, @Nonnull Module module, @Nonnull String name) {
		TaskMetaData task = ProvidedRepositoryFactory.getNullSafe().getTask(customer, module, name);
		return (task == null) ? null : XMLMetaData.marshalTask(task, false);
	}
}
