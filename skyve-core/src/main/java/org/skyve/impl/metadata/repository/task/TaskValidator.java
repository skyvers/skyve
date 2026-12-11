package org.skyve.impl.metadata.repository.task;

import java.io.File;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;

import org.skyve.impl.metadata.behaviour.IfStatement;
import org.skyve.impl.metadata.behaviour.InvokeStatement;
import org.skyve.impl.metadata.behaviour.InvokeStaticStatement;
import org.skyve.impl.metadata.behaviour.MethodArgument;
import org.skyve.impl.metadata.behaviour.SetStatement;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.task.TaskImplementation;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Validates a task against the metadata of a customer, and scans what its steps can reach: one validator for every
 * store and every point (decision 12: {@code generateDomain}, the stored-task editor, startup and before a run), and
 * for behaviour action files (P6). It returns every problem it finds, never only the first.
 *
 * <p>The checks are the contract's (the name is the repository's, see
 * {@code LocalDesignRepository.validateCustomerForGenerateDomain}): exactly one of {@code <steps>} and {@code <java>};
 * the roles are the module's; the inputs are bound to attributes that exist (inherited ones included), or typed, with
 * defaults that parse as their type, and collection inputs with their nested inputs; each output is bound or typed and
 * assigned by a {@code get}, {@code find} or {@code call}; a Java class implements {@link TaskImplementation}; the steps
 * are walked by {@link TaskWalker}, which checks every statement against the current document and types every
 * expression through {@code TaskExpressionEvaluator.typeOf} (the task mode, never the full EL); the declared effect is
 * at least the steps' (the plan's derivation, from metadata actions' policies only, as {@code generateDomain} cannot
 * instantiate a Java action that may not compile yet); {@code deletes} and {@code external} need
 * {@code confirm="human"}, as does a stored task whose steps meet a view's confirmation text (P10); and a stored task
 * keeps P18's five rules.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class TaskValidator {
	/**
	 * The most calls deep a task may nest: a task calling one calling one, and so on, this many times. The runner's
	 * depth limit is at least this.
	 */
	public static final int MAX_CALL_DEPTH = 5;

	/** The path of the task's root element, for the problems of its attributes. */
	private static final String TASK = "task";
	/** A decimal literal, as the wire takes one ({@code AgentValues}). */
	private static final Pattern PLAIN_DECIMAL = Pattern.compile("-?\\d+(\\.\\d+)?");
	/** A date literal. */
	private static final DateTimeFormatter DATE = DateTimeFormatter.ofPattern("uuuu-MM-dd").withResolverStyle(ResolverStyle.STRICT);
	/** A time literal. */
	private static final DateTimeFormatter TIME = DateTimeFormatter.ofPattern("HH:mm:ss").withResolverStyle(ResolverStyle.STRICT);
	/** A date and time literal. */
	private static final DateTimeFormatter DATE_TIME = DateTimeFormatter.ofPattern("uuuu-MM-dd'T'HH:mm:ss").withResolverStyle(ResolverStyle.STRICT);

	/**
	 * Prevents construction: the validator is static.
	 */
	private TaskValidator() {
		// static
	}

	/**
	 * Validates a task as the customer's metadata resolves it: the contract, the inputs and outputs, the roles, every
	 * statement's documents, bindings, actions and expressions (with their types), the effect and confirmation,
	 * {@code call} cycles and depth, and the rules of the task's store (P18).
	 *
	 * @param customer the customer whose metadata (with its overrides) the task is checked against; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param store where the task is kept, which sets the rules that apply; never {@code null}
	 * @return every problem found, in the order of the file; never {@code null}, and empty for a valid task
	 */
	public static @Nonnull List<TaskProblem> validate(@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull TaskMetaData task,
														@Nonnull TaskStore store) {
		List<TaskProblem> result = new ArrayList<>();
		boolean stored = (store != TaskStore.file);
		TaskStatements steps = task.getSteps();
		TaskJava java = task.getJava();
		if ((steps == null) && (java == null)) {
			result.add(new TaskProblem(TASK, TaskProblem.IMPLEMENTATION, "A task has <steps> or <java>, and this one has neither"));
		}
		else if ((steps != null) && (java != null)) {
			result.add(new TaskProblem(TASK, TaskProblem.IMPLEMENTATION, "A task has <steps> or <java>, and this one has both"));
		}
		if (stored && (task.getSurface() != null)) {
			result.add(new TaskProblem(TASK + "@surface", TaskProblem.STORED_SURFACE, "A stored task is never surfaced as a tool of its own"));
		}
		roles(module, task, result);
		Set<String> names = new HashSet<>();
		inputs(customer, module, task.getInputs(), "inputs", null, names, result);
		outputs(customer, module, task.getOutputs(), names, result);
		if (java != null) {
			if (stored) {
				result.add(new TaskProblem("java", TaskProblem.STORED_JAVA, "A stored task may not have a Java implementation"));
			}
			else {
				javaClass(java.getClassName(), result);
			}
		}

		TaskWalker walker = new TaskWalker(customer, module, store, false, List.of(key(module, task)));
		walker.walk(TaskTypes.inputTypes(customer, module, task), steps, task.getOnFailure());
		result.addAll(walker.problems());
		if (steps != null) {
			assignedOutputs(task, walker, result);
		}

		TaskEffect declared = task.getEffect();
		TaskScan scan = walker.scan();
		TaskEffect derived = scan.effect();
		if ((steps != null) && (declared.compareTo(derived) < 0)) {
			result.add(new TaskProblem(TASK + "@effect", TaskProblem.EFFECT, "The steps can have the effect " + derived + ", more than the declared " + declared));
		}
		confirm(task, (declared.compareTo(derived) < 0) ? derived : declared, stored && (! scan.confirms().isEmpty()), result);
		return result;
	}

	/**
	 * Scans what a task's steps can reach: the derived effect, the view confirm texts and the holds, walking each
	 * statement, each callee's steps, and the server handlers of the {@code agent} UX/UI view's widgets it touches
	 * (P10). A Java task (or one that calls a Java task) cannot be scanned: its scan has the declared effect and says
	 * {@link TaskScan#scanned() scanned} {@code false}.
	 *
	 * @param customer the customer whose metadata (with its overrides) the steps resolve against; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param javaActions {@code true} to read the agent policy of Java actions too, which instantiates them (at run
	 * 			time and in {@code describeTask}); {@code false} for metadata actions only, as {@code generateDomain}
	 * 			does, where a Java action's class may not compile yet (P10)
	 * @return what the steps can reach; never {@code null}
	 */
	public static @Nonnull TaskScan scan(@Nonnull Customer customer,
											@Nonnull Module module,
											@Nonnull TaskMetaData task,
											boolean javaActions) {
		TaskStatements steps = task.getSteps();
		TaskEffect declared = task.getEffect();
		if (steps == null) {
			return new TaskScan(declared, List.of(), List.of(), false);
		}
		TaskWalker walker = new TaskWalker(customer, module, TaskStore.file, javaActions, List.of(key(module, task)));
		walker.walk(TaskTypes.inputTypes(customer, module, task), steps, task.getOnFailure());
		TaskScan result = walker.scan();
		// what a called Java task reaches is not known: the declared effect stands for it
		TaskEffect effect = result.effect();
		if ((! result.scanned()) && (declared.compareTo(effect) > 0)) {
			result = new TaskScan(declared, result.confirms(), result.holds(), false);
		}
		return result;
	}

	/**
	 * Validates a behaviour action file's statements against its document: every binding resolves (inherited
	 * attributes and index forms included), and every expression validates with the full expression language, as the
	 * file is deployed code (P6); an {@code if}'s condition is a boolean.
	 *
	 * @param customer the customer whose metadata (with its overrides) the action is checked against; never {@code null}
	 * @param document the action's document; never {@code null}
	 * @param action the action; never {@code null}
	 * @return every problem found, in the order of the file; never {@code null}, and empty for a valid action
	 */
	public static @Nonnull List<TaskProblem> validateAction(@Nonnull Customer customer,
																@Nonnull Document document,
																@Nonnull ActionMetaData action) {
		List<TaskProblem> result = new ArrayList<>();
		Module module = TaskBindings.moduleOf(customer, document);
		statements(customer, module, document, "statements", action.getStatements(), result);
		return result;
	}

	// ======== behaviour actions ========

	/**
	 * Validates a list of behaviour statements.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the action's document; never {@code null}
	 * @param path the list's path; never {@code null}
	 * @param statements the statements; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void statements(@Nonnull Customer customer,
									@Nonnull Module module,
									@Nonnull Document document,
									@Nonnull String path,
									@Nonnull List<StatementMetaData> statements,
									@Nonnull List<TaskProblem> result) {
		int i = 0;
		for (StatementMetaData statement : statements) {
			String at = path + '[' + i++ + ']';
			if (statement instanceof IfStatement ifStatement) {
				at += ".if";
				expression(customer, module, document, at + "@condition", ifStatement.getCondition(), Boolean.class, result);
				statements(customer, module, document, at + ".then", ifStatement.getThenStatements(), result);
				statements(customer, module, document, at + ".else", ifStatement.getElseStatements(), result);
			}
			else if (statement instanceof SetStatement set) {
				at += ".set";
				String binding = set.getBinding();
				try {
					TaskBindings.resolve(customer, document, binding, true);
				}
				catch (MetaDataException e) {
					result.add(new TaskProblem(at + "@binding", TaskProblem.BINDING, TaskWalker.message(e)));
				}
				expression(customer, module, document, at + "@expression", set.getExpression(), null, result);
			}
			else if (statement instanceof InvokeStatement invoke) {
				at += (invoke instanceof InvokeStaticStatement) ? ".invokeStatic" : ".invoke";
				int j = 0;
				for (MethodArgument argument : invoke.getArguments()) {
					expression(customer, module, document, at + ".arguments[" + j++ + "]@expression", argument.getExpression(), null, result);
				}
			}
		}
	}

	/**
	 * Validates a behaviour expression with the full expression language, as the document's conditions are validated.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the action's document; never {@code null}
	 * @param path the attribute's path; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @param returnType the type it must have, or {@code null} for any (a {@code set} coerces its value at run time)
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void expression(@Nonnull Customer customer,
									@Nonnull Module module,
									@Nonnull Document document,
									@Nonnull String path,
									@Nonnull String expression,
									@Nullable Class<?> returnType,
									@Nonnull List<TaskProblem> result) {
		String error = ExpressionEvaluator.validate(expression, returnType, customer, module, document);
		if (error != null) {
			result.add(new TaskProblem(path, TaskProblem.EXPRESSION, expression + " is not valid: " + error));
		}
	}

	// ======== the contract ========

	/**
	 * Checks that the task's roles are its module's.
	 *
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void roles(@Nonnull Module module, @Nonnull TaskMetaData task, @Nonnull List<TaskProblem> result) {
		int i = 0;
		for (TaskRole role : task.getRoles()) {
			String name = role.getName();
			if (module.getRole(name) == null) {
				result.add(new TaskProblem("roles[" + i + "]@name", TaskProblem.ROLE, "Module " + module.getName() + " has no role " + name));
			}
			i++;
		}
	}

	/**
	 * Checks a list of inputs, the task's or a collection input's nested ones.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param inputs the inputs; never {@code null}
	 * @param path the list's path; never {@code null}
	 * @param element the document of a collection input's items, for its nested inputs; {@code null} for the task's
	 * @param names the names given so far in this list's scope, added to; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	@SuppressWarnings("java:S107") // the recursion carries its scope
	private static void inputs(@Nonnull Customer customer,
								@Nonnull Module module,
								@Nonnull List<TaskInput> inputs,
								@Nonnull String path,
								@Nullable Document element,
								@Nonnull Set<String> names,
								@Nonnull List<TaskProblem> result) {
		int i = 0;
		for (TaskInput input : inputs) {
			String at = path + '[' + i++ + ']';
			String name = input.getName();
			name(at, name, names, result);
			TaskInputType type = input.getType();
			TaskBindings.Target target = inputTarget(customer, module, input, at, type, element, result);
			Attribute attribute = (target == null) ? null : target.attribute();
			AttributeType attributeType = attributeType(type, attribute);
			collection(customer, module, input, at, target, attributeType, result);
			String defaultValue = input.getDefault();
			if ((defaultValue != null) && (attributeType != null)) {
				defaultValue(at + "@default", defaultValue, attributeType, attribute, result);
			}
		}
	}

	/**
	 * Checks that an input is bound (document and attribute) or typed (type), one only, and resolves a bound one.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param input the input; never {@code null}
	 * @param at the input's path; never {@code null}
	 * @param type the input's type, or {@code null} for a bound input
	 * @param element the document of a collection input's items, for its nested inputs; {@code null} for the task's
	 * @param result the problems found so far, added to; never {@code null}
	 * @return what a bound input resolves to, or {@code null} for a typed input or one that did not resolve (reported)
	 */
	private static @Nullable TaskBindings.Target inputTarget(@Nonnull Customer customer,
																@Nonnull Module module,
																@Nonnull TaskInput input,
																@Nonnull String at,
																@Nullable TaskInputType type,
																@Nullable Document element,
																@Nonnull List<TaskProblem> result) {
		String name = input.getName();
		String moduleName = input.getModule();
		String documentName = input.getDocument();
		String binding = input.getAttribute();
		boolean bound = (documentName != null) || (binding != null) || (moduleName != null);
		if (bound && (type != null)) {
			result.add(new TaskProblem(at, TaskProblem.INPUT, name + " is bound (document and attribute) and typed (type) both: give one"));
		}
		else if (bound) {
			return boundTarget(customer, module, at, moduleName, documentName, binding, element, result);
		}
		else if (type == null) {
			result.add(new TaskProblem(at, TaskProblem.INPUT, name + " is neither bound (document and attribute) nor typed (type)"));
		}
		return null;
	}

	/**
	 * Returns an input's attribute type: its type's, else its bound attribute's.
	 *
	 * @param type the input's type, or {@code null} for a bound input
	 * @param attribute the bound input's attribute, or {@code null}
	 * @return the attribute type, or {@code null} when the input did not resolve
	 */
	private static @Nullable AttributeType attributeType(@Nullable TaskInputType type, @Nullable Attribute attribute) {
		if (type != null) {
			return type.attributeType();
		}
		return (attribute == null) ? null : attribute.getAttributeType();
	}

	/**
	 * Checks a collection input's {@code max} and nested inputs, and that only a collection input has them.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param input the input; never {@code null}
	 * @param at the input's path; never {@code null}
	 * @param target what the input is bound to, or {@code null} for a typed input or one that did not resolve
	 * @param attributeType the input's type, or {@code null} when it did not resolve
	 * @param result the problems found so far, added to; never {@code null}
	 */
	@SuppressWarnings("java:S107") // one input's parts
	private static void collection(@Nonnull Customer customer,
									@Nonnull Module module,
									@Nonnull TaskInput input,
									@Nonnull String at,
									@Nullable TaskBindings.Target target,
									@Nullable AttributeType attributeType,
									@Nonnull List<TaskProblem> result) {
		boolean collection = (attributeType == AttributeType.collection) || (attributeType == AttributeType.inverseMany);
		List<TaskInput> nested = input.getInputs();
		Integer max = input.getMax();
		if (! collection) {
			if ((! nested.isEmpty()) && (attributeType != null)) {
				result.add(new TaskProblem(at, TaskProblem.INPUT, "Only a collection input has nested inputs"));
			}
			if ((max != null) && (attributeType != null)) {
				result.add(new TaskProblem(at + "@max", TaskProblem.INPUT, "Only a collection input has a max"));
			}
			return;
		}
		if ((max != null) && (max.intValue() < 1)) {
			result.add(new TaskProblem(at + "@max", TaskProblem.INPUT, "max must be at least 1, not " + max));
		}
		if (nested.isEmpty()) {
			result.add(new TaskProblem(at, TaskProblem.INPUT, "A collection input names the fields of its items by nested inputs"));
		}
		else if (target != null) {
			// a collection's document resolves: the document's own validation, which runs first, checks it
			Document element = TaskBindings.related(customer, target);
			inputs(customer, module, nested, at + ".inputs", element, new HashSet<>(), result);
		}
	}

	/**
	 * Resolves a bound input's or output's attribute: on its document, or on a collection input's element document for
	 * a nested input, which names its attribute only.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param at the input's path; never {@code null}
	 * @param moduleName the {@code module} attribute, or {@code null}
	 * @param documentName the {@code document} attribute, or {@code null}
	 * @param binding the {@code attribute} attribute, or {@code null}
	 * @param element the element document of a nested input, or {@code null} for the task's inputs
	 * @param result the problems found so far, added to; never {@code null}
	 * @return what the input is bound to, or {@code null} (reported) when it does not resolve to an attribute
	 */
	@SuppressWarnings("java:S107") // one binding's parts
	private static @Nullable TaskBindings.Target boundTarget(@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull String at,
														@Nullable String moduleName,
														@Nullable String documentName,
														@Nullable String binding,
														@Nullable Document element,
														@Nonnull List<TaskProblem> result) {
		if (binding == null) {
			result.add(new TaskProblem(at, TaskProblem.INPUT, "A bound input or output names its attribute"));
			return null;
		}
		Document document = element;
		if (element == null) {
			if (documentName == null) {
				result.add(new TaskProblem(at, TaskProblem.INPUT, "A bound input or output names its document"));
				return null;
			}
			document = boundDocument(customer, module, at, moduleName, documentName, result);
		}
		else if ((documentName != null) && (! documentName.equals(element.getName()))) {
			result.add(new TaskProblem(at + "@document", TaskProblem.DOCUMENT, "A nested input is on its collection's documents, " + TaskBindings.qualifiedName(element) + ", not " + documentName));
		}
		if (document == null) {
			return null;
		}
		try {
			TaskBindings.Target target = TaskBindings.resolve(customer, document, binding, false);
			if (target.attribute() == null) {
				result.add(new TaskProblem(at + "@attribute", TaskProblem.BINDING, binding + " is an implicit attribute, which is not an input's or an output's"));
				return null;
			}
			return target;
		}
		catch (MetaDataException e) {
			result.add(new TaskProblem(at + "@attribute", TaskProblem.BINDING, TaskWalker.message(e)));
			return null;
		}
	}

	/**
	 * Resolves a bound input's or output's document.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param at the input's path; never {@code null}
	 * @param moduleName the {@code module} attribute, or {@code null} for the task's module
	 * @param documentName the {@code document} attribute; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 * @return the document, or {@code null} (reported) when it does not resolve
	 */
	private static @Nullable Document boundDocument(@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull String at,
														@Nullable String moduleName,
														@Nonnull String documentName,
														@Nonnull List<TaskProblem> result) {
		Module documentModule = module;
		if (moduleName != null) {
			documentModule = null;
			for (Module candidate : customer.getModules()) {
				if (moduleName.equals(candidate.getName())) {
					documentModule = candidate;
				}
			}
			if (documentModule == null) {
				result.add(new TaskProblem(at + "@module", TaskProblem.MODULE, "Customer " + customer.getName() + " has no module " + moduleName));
				return null;
			}
		}
		if (! documentModule.getDocumentRefs().containsKey(documentName)) {
			result.add(new TaskProblem(at + "@document", TaskProblem.DOCUMENT, "Module " + documentModule.getName() + " has no document " + documentName));
			return null;
		}
		// a document the module refers to loads: the module's own validation, which runs first, checks it
		return documentModule.getDocument(customer, documentName);
	}

	/**
	 * Checks that an input's {@code default} is a literal of its type.
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param value the default; never {@code null}
	 * @param type the input's type; never {@code null}
	 * @param attribute the bound attribute, or {@code null} for a typed input
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void defaultValue(@Nonnull String at,
										@Nonnull String value,
										@Nonnull AttributeType type,
										@Nullable Attribute attribute,
										@Nonnull List<TaskProblem> result) {
		Object literal;
		try {
			literal = literal(value, type, attribute);
		}
		catch (@SuppressWarnings("unused") NumberFormatException | DateTimeParseException e) {
			literal = null;
		}
		if (literal == null) {
			result.add(new TaskProblem(at, TaskProblem.DEFAULT, value + " is not a literal " + type + " (dates as 2026-12-31, times as 13:45:00, date-times as 2026-12-31T13:45:00, decimals as 12.50; an association, collection or content takes no default)"));
		}
	}

	/**
	 * Reads a literal of a type.
	 *
	 * @param value the literal; never {@code null}
	 * @param type the type; never {@code null}
	 * @param attribute the bound attribute, or {@code null} for a typed input
	 * @return the value read, or {@code null} if the literal is not one of the type, or the type takes no literal
	 * @throws NumberFormatException if a whole number does not parse
	 * @throws DateTimeParseException if a date or time does not parse
	 */
	private static @Nullable Object literal(@Nonnull String value, @Nonnull AttributeType type, @Nullable Attribute attribute) {
		return switch (type) {
			case text, memo, markup, colour, id -> value;
			case integer -> Integer.valueOf(value);
			case longInteger -> Long.valueOf(value);
			case decimal2, decimal5, decimal10 -> PLAIN_DECIMAL.matcher(value).matches() ? new BigDecimal(value) : null;
			case bool -> ("true".equals(value) || "false".equals(value)) ? Boolean.valueOf(value) : null;
			case date -> LocalDate.parse(value, DATE);
			case time -> LocalTime.parse(value, TIME);
			case dateTime, timestamp -> LocalDateTime.parse(value, DATE_TIME);
			case enumeration -> isCode(attribute, value) ? value : null;
			default -> null;
		};
	}

	/**
	 * Returns whether a value is a code of an enumeration attribute.
	 *
	 * @param attribute the attribute, or {@code null}
	 * @param value the value; never {@code null}
	 * @return {@code true} if the attribute is an enumeration with the code
	 */
	private static boolean isCode(@Nullable Attribute attribute, @Nonnull String value) {
		if (attribute instanceof Enumeration enumeration) {
			for (EnumeratedValue enumerated : enumeration.getValues()) {
				if (value.equals(enumerated.getCode())) {
					return true;
				}
			}
		}
		return false;
	}

	/**
	 * Checks the outputs: each bound or typed, and named once.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param outputs the outputs; never {@code null}
	 * @param names the names given so far (the inputs'), added to; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void outputs(@Nonnull Customer customer,
									@Nonnull Module module,
									@Nonnull List<TaskOutput> outputs,
									@Nonnull Set<String> names,
									@Nonnull List<TaskProblem> result) {
		int i = 0;
		for (TaskOutput output : outputs) {
			String at = "outputs[" + i++ + ']';
			String name = output.getName();
			name(at, name, names, result);
			String documentName = output.getDocument();
			String binding = output.getAttribute();
			String moduleName = output.getModule();
			TaskInputType type = output.getType();
			boolean bound = (documentName != null) || (binding != null) || (moduleName != null);
			if (bound && (type != null)) {
				result.add(new TaskProblem(at, TaskProblem.OUTPUT, name + " is bound (document and attribute) and typed (type) both: give one"));
			}
			else if (bound) {
				boundTarget(customer, module, at, moduleName, documentName, binding, null, result);
			}
			else if (type == null) {
				result.add(new TaskProblem(at, TaskProblem.OUTPUT, name + " is neither bound (document and attribute) nor typed (type)"));
			}
		}
	}

	/**
	 * Checks that every output is assigned by a {@code get}, {@code find} or {@code call} of the steps.
	 *
	 * @param task the task; never {@code null}
	 * @param walker the walk of its steps; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void assignedOutputs(@Nonnull TaskMetaData task, @Nonnull TaskWalker walker, @Nonnull List<TaskProblem> result) {
		int i = 0;
		for (TaskOutput output : task.getOutputs()) {
			String name = output.getName();
			if (! walker.assigns(name)) {
				result.add(new TaskProblem("outputs[" + i + "]@name", TaskProblem.OUTPUT, "No get, find or call of the steps assigns " + name));
			}
			i++;
		}
	}

	/**
	 * Checks an input's or output's name: not reserved, and not given before.
	 *
	 * @param at its path; never {@code null}
	 * @param name the name; never {@code null}
	 * @param names the names given so far, added to; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void name(@Nonnull String at, @Nonnull String name, @Nonnull Set<String> names, @Nonnull List<TaskProblem> result) {
		if (TaskWalker.RESERVED_NAMES.contains(name)) {
			result.add(new TaskProblem(at + "@name", TaskProblem.RESERVED, name + " is reserved for expressions"));
		}
		if (! names.add(name)) {
			result.add(new TaskProblem(at + "@name", TaskProblem.DUPLICATE, name + " is given twice"));
		}
	}

	/**
	 * Checks a Java task's class: it loads and implements {@link TaskImplementation}, or, as the repository accepts a
	 * Java action that is not compiled yet when it does not load classes, its source is in the metadata's tree (a
	 * {@code generateDomain} run before the class compiles).
	 *
	 * @param className the class's name; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void javaClass(@Nonnull String className, @Nonnull List<TaskProblem> result) {
		String at = "java@className";
		try {
			Class<?> type = Thread.currentThread().getContextClassLoader().loadClass(className);
			if ((! TaskImplementation.class.isAssignableFrom(type)) || type.isInterface() || Modifier.isAbstract(type.getModifiers())) {
				result.add(new TaskProblem(at, TaskProblem.JAVA, className + " is not a class implementing " + TaskImplementation.class.getName()));
			}
		}
		catch (@SuppressWarnings("unused") ClassNotFoundException | LinkageError e) {
			String basePath = UtilImpl.getAbsoluteBasePath();
			if ((basePath == null) || (! new File(basePath + className.replace('.', '/') + ".java").exists())) {
				result.add(new TaskProblem(at, TaskProblem.JAVA, "There is no class " + className));
			}
		}
	}

	/**
	 * Checks the task's {@code confirm}: {@code human} for an effect of {@code deletes} or {@code external}, and for a
	 * stored task whose steps meet a view's confirmation text (P10, P18).
	 *
	 * @param task the task; never {@code null}
	 * @param effect the stronger of the declared and the derived effect; never {@code null}
	 * @param storedConfirms whether the task is stored and its steps meet a view's confirmation text
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void confirm(@Nonnull TaskMetaData task,
									@Nonnull TaskEffect effect,
									boolean storedConfirms,
									@Nonnull List<TaskProblem> result) {
		if (task.getConfirm() == TaskConfirm.human) {
			return;
		}
		if (effect.compareTo(TaskEffect.deletes) >= 0) {
			result.add(new TaskProblem(TASK + "@confirm", TaskProblem.CONFIRM, "A task whose effect is " + effect + " needs confirm=\"human\""));
		}
		else if (storedConfirms) {
			result.add(new TaskProblem(TASK + "@confirm", TaskProblem.CONFIRM, "A stored task whose steps meet a view's confirmation text needs confirm=\"human\""));
		}
	}

	/**
	 * Returns a task's key.
	 *
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return {@code <module>.<Name>}; never {@code null}
	 */
	private static @Nonnull String key(@Nonnull Module module, @Nonnull TaskMetaData task) {
		return module.getName() + '.' + task.getName();
	}
}
