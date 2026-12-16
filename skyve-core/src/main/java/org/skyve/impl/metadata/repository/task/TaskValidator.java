package org.skyve.impl.metadata.repository.task;

import java.io.File;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Supplier;

import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.metadata.behaviour.ForEachStatement;
import org.skyve.impl.metadata.behaviour.IfStatement;
import org.skyve.impl.metadata.behaviour.InvokeStatement;
import org.skyve.impl.metadata.behaviour.InvokeStaticStatement;
import org.skyve.impl.metadata.behaviour.MethodArgument;
import org.skyve.impl.metadata.behaviour.SetStatement;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.impl.metadata.repository.MetadataExpressionWarnings;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.Attribute.UsageType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.task.TaskImplementation;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELProcessor;

/**
 * Validates a task against the metadata of a customer, and scans what its steps can reach: one validator for every
 * store and every point (decision 12: {@code generateDomain}, the stored-task editor, startup and before a run), and
 * for behaviour action files (P6). It returns every problem it finds, never only the first.
 *
 * <p>The checks are the contract's (the name is the repository's, see
 * {@code LocalDesignRepository.validateCustomerForGenerateDomain}): exactly one of {@code <steps>} and {@code <java>};
 * the roles are the module's; the inputs are bound to attributes that exist (inherited ones included) and are not
 * inverses, or typed, with defaults that parse as their type (as the runner reads them, {@link TaskLiterals}), and
 * collection inputs with their nested inputs; each output is bound (not to a collection or an inverse) or typed, and
 * assigned by a {@code get}, {@code find} or {@code call}; no input or output is bound to an attribute an agent is
 * never told of ({@code secret}, or usage {@code view}); no input, output or variable has a name of the expression
 * context's or of an expression function; a Java class implements {@link TaskImplementation}; the steps
 * are walked by {@link TaskWalker}, which checks every statement against the current document and types every
 * expression through {@code TaskExpressionEvaluator.typeOf} (the task mode, never the full EL); the declared effect is
 * at least the steps' (the plan's derivation, from metadata actions' policies only, as {@code generateDomain} cannot
 * instantiate a Java action that may not compile yet); {@code deletes} and {@code external} need
 * {@code confirm="human"}, as does a stored task whose steps meet a view's confirmation text (P10), while a file
 * task with {@code confirm="none"} confirms each such text with {@code confirmed="true"}; every binding a statement
 * names is on a widget of the agent view that the statement can use (D-C); and a stored task keeps P18's five rules.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class TaskValidator {
	/**
	 * The most calls deep a task may nest: a task calling one calling one, and so on, this many times. The runner's
	 * depth limit is at least this.
	 */
	public static final int MAX_CALL_DEPTH = 5;
	/** The most characters of an {@code ask}'s title or an option's label, as of a stored definition's name. */
	public static final int MAX_ASK_LABEL = 100;
	/** The most characters of an {@code ask}'s message, as of a stored definition's description. */
	public static final int MAX_ASK_MESSAGE = 500;

	/** The path of the task's root element, for the problems of its attributes. */
	private static final String TASK = "task";
	/** The start of an {@code el} expression, which a behaviour {@code forEach}'s variables are defined for. */
	private static final String EL_START = '{' + ELExpressionEvaluator.EL_PREFIX + ':';
	/** A problem path's suffix for a {@code binding} attribute. */
	private static final String AT_BINDING = "@binding";
	/** A problem path's suffix for a {@code name} attribute. */
	private static final String AT_NAME = "@name";
	/** A problem path's suffix for an {@code attribute} attribute. */
	private static final String AT_ATTRIBUTE = "@attribute";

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
	 * @return every problem found, in the order checked (the root, roles, inputs, outputs, then the steps); never
	 * 			{@code null}, and empty for a valid task
	 */
	public static @Nonnull List<TaskProblem> validate(@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull TaskMetaData task,
														@Nonnull TaskStore store) {
		List<TaskProblem> result = new ArrayList<>();
		String name = required(TASK, "name", task::getName, result);
		boolean stored = (store != TaskStore.file);
		TaskStatements steps = task.getSteps();
		TaskJava java = task.getJava();
		implementation(task, steps, java, stored, result);
		surfacedToolName(module, task, name, stored, result);
		roles(module, task, result);
		Set<String> names = new HashSet<>();
		inputs(customer, module, task.getInputs(), "inputs", null, names, result);
		outputs(customer, module, task.getOutputs(), names, result);
		if (java != null) {
			javaImplementation(java, stored, result);
		}

		TaskWalker walker = new TaskWalker(customer, module, store, false, task.getConfirm() == TaskConfirm.human, List.of(key(module, task)));
		walker.walk(TaskTypes.inputTypes(customer, module, task), steps, task.getOnFailure());
		result.addAll(walker.problems());
		if (steps != null) {
			assignedOutputs(task, walker, result);
		}
		effect(task, steps != null, stored, walker.scan(), result);
		return result;
	}

	/**
	 * Checks that a task has exactly one of {@code <steps>} and {@code <java>}, and that a stored task is not
	 * surfaced.
	 *
	 * @param task the task; never {@code null}
	 * @param steps its steps, or {@code null}
	 * @param java its Java implementation, or {@code null}
	 * @param stored whether the task is stored
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void implementation(@Nonnull TaskMetaData task,
										@Nullable TaskStatements steps,
										@Nullable TaskJava java,
										boolean stored,
										@Nonnull List<TaskProblem> result) {
		if ((steps == null) && (java == null)) {
			result.add(new TaskProblem(TASK, TaskProblem.IMPLEMENTATION, "A task has <steps> or <java>, and this one has neither"));
		}
		else if ((steps != null) && (java != null)) {
			result.add(new TaskProblem(TASK, TaskProblem.IMPLEMENTATION, "A task has <steps> or <java>, and this one has both"));
		}
		if (stored && (task.getSurface() != null)) {
			result.add(new TaskProblem(TASK + "@surface", TaskProblem.STORED_SURFACE, "A stored task is never surfaced as a tool of its own"));
		}
	}

	/**
	 * Checks a task's Java implementation: not in a stored task, and a class implementing {@link TaskImplementation}.
	 *
	 * @param java the implementation; never {@code null}
	 * @param stored whether the task is stored
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void javaImplementation(@Nonnull TaskJava java, boolean stored, @Nonnull List<TaskProblem> result) {
		if (stored) {
			result.add(new TaskProblem("java", TaskProblem.STORED_JAVA, "A stored task may not have a Java implementation"));
			return;
		}
		String className = required("java", "className", java::getClassName, result);
		if (className != null) {
			javaClass(className, result);
		}
	}

	/**
	 * Checks the declared effect: at least the steps', and with the confirmation the stronger of the two needs.
	 *
	 * @param task the task; never {@code null}
	 * @param hasSteps whether the task has steps, whose effect the scan derived
	 * @param stored whether the task is stored
	 * @param scan what the steps reach; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void effect(@Nonnull TaskMetaData task, boolean hasSteps, boolean stored, @Nonnull TaskScan scan, @Nonnull List<TaskProblem> result) {
		TaskEffect declared = required(TASK, "effect", task::getEffect, result);
		if (declared == null) {
			return;
		}
		TaskEffect derived = scan.effect();
		if (hasSteps && (declared.compareTo(derived) < 0)) {
			result.add(new TaskProblem(TASK + "@effect", TaskProblem.EFFECT, "The steps can have the effect " + derived + ", more than the declared " + declared));
		}
		confirm(task, (declared.compareTo(derived) < 0) ? derived : declared, stored && (! scan.confirms().isEmpty()), result);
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
			return new TaskScan(declared, List.of(), List.of(), false, false);
		}
		TaskWalker walker = new TaskWalker(customer, module, TaskStore.file, javaActions, task.getConfirm() == TaskConfirm.human, List.of(key(module, task)));
		walker.walk(TaskTypes.inputTypes(customer, module, task), steps, task.getOnFailure());
		TaskScan result = walker.scan();
		// what a called Java task reaches is not known: the declared effect stands for it
		TaskEffect effect = result.effect();
		if ((! result.scanned()) && (declared.compareTo(effect) > 0)) {
			result = new TaskScan(declared, result.confirms(), result.holds(), false, result.handlerActions());
		}
		return result;
	}

	/**
	 * Validates a behaviour action file's statements against its document: every binding resolves (inherited
	 * attributes and index forms included), and every expression validates with the full expression language, as the
	 * file is deployed code (P6); an {@code if}'s condition is a boolean. A {@code forEach}'s binding is a collection,
	 * and its body is validated against the collection's element document, with its {@code var} (and an enclosing
	 * {@code forEach}'s) a variable of {@code {el:...}} expressions, as the body runs.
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
		statements(customer, document, Map.of(), "statements", action.getStatements(), result);
		return result;
	}

	// ======== behaviour actions ========

	/**
	 * Validates a list of behaviour statements.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the statements' current document: the action's, or a {@code forEach}'s element document;
	 * 			never {@code null}
	 * @param variables the documents of the enclosing {@code forEach}es' {@code var}s, by name; never {@code null}
	 * @param path the list's path; never {@code null}
	 * @param statements the statements; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void statements(@Nonnull Customer customer,
									@Nonnull Document document,
									@Nonnull Map<String, Document> variables,
									@Nonnull String path,
									@Nonnull List<StatementMetaData> statements,
									@Nonnull List<TaskProblem> result) {
		int i = 0;
		for (StatementMetaData statement : statements) {
			String at = path + '[' + i++ + ']';
			if (statement instanceof IfStatement ifStatement) {
				at += ".if";
				expression(customer, document, variables, at + "@condition", ifStatement.getCondition(), Boolean.class, result);
				statements(customer, document, variables, at + ".then", ifStatement.getThenStatements(), result);
				statements(customer, document, variables, at + ".else", ifStatement.getElseStatements(), result);
			}
			else if (statement instanceof SetStatement set) {
				at += ".set";
				binding(customer, document, at + AT_BINDING, set.getBinding(), result);
				expression(customer, document, variables, at + "@expression", set.getExpression(), null, result);
			}
			else if (statement instanceof InvokeStatement invoke) {
				at += (invoke instanceof InvokeStaticStatement) ? ".invokeStatic" : ".invoke";
				int j = 0;
				for (MethodArgument argument : invoke.getArguments()) {
					expression(customer, document, variables, at + ".arguments[" + j++ + "]@expression", argument.getExpression(), null, result);
				}
			}
			else if (statement instanceof ForEachStatement forEach) {
				forEach(customer, document, variables, at + ".forEach", forEach, result);
			}
			else {
				// a statement kind added to behaviour.xsd must be validated here too
				throw new IllegalStateException("No validation for the behaviour statement " + statement.getClass().getName() + " at " + at);
			}
		}
	}

	/**
	 * Validates a behaviour {@code set}'s binding: it resolves on the current document, index forms included.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param path the attribute's path; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void binding(@Nonnull Customer customer,
								@Nonnull Document document,
								@Nonnull String path,
								@Nonnull String binding,
								@Nonnull List<TaskProblem> result) {
		try {
			TaskBindings.resolve(customer, document, binding, true);
		}
		catch (MetaDataException e) {
			result.add(new TaskProblem(path, TaskProblem.BINDING, TaskWalker.message(e)));
		}
	}

	/**
	 * Validates a behaviour {@code forEach}: its binding is a collection of the current document (a collection or an
	 * inverse many), and its body is validated against the collection's element document, with its {@code var} added
	 * to the variables. A body whose element document is not known is not validated.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param variables the documents of the enclosing {@code forEach}es' {@code var}s, by name; never {@code null}
	 * @param at the statement's path; never {@code null}
	 * @param forEach the statement; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void forEach(@Nonnull Customer customer,
								@Nonnull Document document,
								@Nonnull Map<String, Document> variables,
								@Nonnull String at,
								@Nonnull ForEachStatement forEach,
								@Nonnull List<TaskProblem> result) {
		String binding = forEach.getBinding();
		Document element = null;
		try {
			TaskBindings.Target target = TaskBindings.resolve(customer, document, binding, true);
			Attribute attribute = target.attribute();
			AttributeType type = (attribute == null) ? null : attribute.getAttributeType();
			if ((type == AttributeType.collection) || (type == AttributeType.inverseMany)) {
				element = TaskBindings.related(customer, target);
			}
			else {
				result.add(new TaskProblem(at + AT_BINDING, TaskProblem.FOR_EACH, binding + " of " + TaskBindings.qualifiedName(document) + " is not a collection"));
			}
		}
		catch (MetaDataException e) {
			result.add(new TaskProblem(at + AT_BINDING, TaskProblem.BINDING, TaskWalker.message(e)));
		}
		if (element != null) {
			Map<String, Document> bodyVariables = variables;
			String varName = forEach.getVar();
			if (varName != null) {
				bodyVariables = new LinkedHashMap<>(variables);
				bodyVariables.put(varName, element);
			}
			statements(customer, element, bodyVariables, at, forEach.getStatements(), result);
		}
	}

	/**
	 * Validates a behaviour expression with the full expression language, as the document's conditions are validated.
	 * An {@code {el:...}} expression in a {@code forEach} body with variables is validated with them defined, as
	 * {@code BeanHost} evaluates it; any other expression as the document's conditions are.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param variables the documents of the enclosing {@code forEach}es' {@code var}s, by name; never {@code null}
	 * @param path the attribute's path; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @param returnType the type it must have, or {@code null} for any (a {@code set} coerces its value at run time)
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void expression(@Nonnull Customer customer,
									@Nonnull Document document,
									@Nonnull Map<String, Document> variables,
									@Nonnull String path,
									@Nonnull String expression,
									@Nullable Class<?> returnType,
									@Nonnull List<TaskProblem> result) {
		String error;
		if ((! variables.isEmpty()) && expression.startsWith(EL_START) && expression.endsWith("}")) {
			error = validateWithVariables(customer, document, variables, expression.substring(EL_START.length(), expression.length() - 1).trim(), returnType);
		}
		else {
			error = ExpressionEvaluator.validate(expression, returnType, customer, TaskBindings.moduleOf(customer, document), document);
		}
		error = MetadataExpressionWarnings.adviseBehaviour(error, expression, customer, document, variables, returnType);
		if (error != null) {
			result.add(new TaskProblem(path, TaskProblem.EXPRESSION, expression + " is not valid: " + error));
		}
		else {
			MetadataExpressionWarnings.checkBehaviour(path, expression, customer, document, variables, returnType);
		}
	}

	/**
	 * Validates an {@code el} expression against a document with the {@code forEach} variables defined, each typed by
	 * its element document, as the validation of a document's conditions types {@code bean}.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the current document, typing {@code bean}; never {@code null}
	 * @param variables the documents of the variables, by name; never {@code null}
	 * @param el the expression without its prefix and suffix; never {@code null}
	 * @param returnType the type it must have, or {@code null} for any
	 * @return what is wrong, or {@code null} when it is valid
	 */
	private static @Nullable String validateWithVariables(@Nonnull Customer customer,
															@Nonnull Document document,
															@Nonnull Map<String, Document> variables,
															@Nonnull String el,
															@Nullable Class<?> returnType) {
		ELProcessor processor = ELExpressionEvaluator.newSkyveValidationProcessor(customer, document);
		variables.forEach(processor::defineBean);
		Object evaluation;
		try {
			evaluation = processor.eval(el);
		}
		catch (RuntimeException e) {
			String message = e.getMessage();
			return (message == null) ? (el + " is malformed and caused an exception " + e.getClass()) : message;
		}
		if ((returnType == null) || (evaluation == null)) {
			return null;
		}
		Class<?> type = (evaluation instanceof Class<?> evaluationClass) ? evaluationClass : evaluation.getClass();
		return returnType.isAssignableFrom(type) ? null : (el + " is a " + type.getSimpleName() + ", not a " + returnType.getSimpleName());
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
			String at = "roles[" + i++ + ']';
			String name = required(at, "name", role::getName, result);
			if ((name != null) && (module.getRole(name) == null)) {
				result.add(new TaskProblem(at + AT_NAME, TaskProblem.ROLE, "Module " + module.getName() + " has no role " + name));
			}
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
			String name = name(at, input::getName, names, result);
			Declared declared = new Declared(name, input.getModule(), input.getDocument(), input.getAttribute(), input.getType(), TaskProblem.INPUT);
			TaskBindings.Target target = target(customer, module, at, declared, element, result);
			Attribute attribute = (target == null) ? null : target.attribute();
			if ((attribute == null) || described(at, attribute, result)) {
				value(customer, module, input, at, target, attribute, result);
			}
		}
	}

	/**
	 * Checks what an input's value can be, once its declaration is checked: not an inverse, a collection input's
	 * nested inputs, and its default.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param input the input; never {@code null}
	 * @param at the input's path; never {@code null}
	 * @param target what it is bound to, or {@code null} for a typed input or one that does not resolve
	 * @param attribute the target's attribute, or {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void value(@Nonnull Customer customer,
								@Nonnull Module module,
								@Nonnull TaskInput input,
								@Nonnull String at,
								@Nullable TaskBindings.Target target,
								@Nullable Attribute attribute,
								@Nonnull List<TaskProblem> result) {
		AttributeType attributeType = attributeType(input.getType(), attribute);
		if ((attributeType == AttributeType.inverseOne) || (attributeType == AttributeType.inverseMany)) {
			// an inverse is set from the records that point at this one, so no value of a run's sets it
			result.add(new TaskProblem(at + AT_ATTRIBUTE,
										TaskProblem.TYPE,
										input.getAttribute() + " is an inverse, which an input cannot be: an input sets a field, an association or a collection"));
			return;
		}
		collection(customer, module, input, at, target, attributeType, result);
		String defaultValue = input.getDefault();
		if ((defaultValue != null) && (attributeType != null)) {
			defaultValue(at + "@default", defaultValue, attributeType, attribute, result);
		}
	}

	/**
	 * What an input or output declares of its value: bound to an attribute, or typed.
	 *
	 * @param name its name, or {@code null} when it is left out (reported)
	 * @param moduleName the {@code module} attribute, or {@code null}
	 * @param documentName the {@code document} attribute, or {@code null}
	 * @param binding the {@code attribute} attribute, or {@code null}
	 * @param type the {@code type} attribute, or {@code null}
	 * @param code the problem code for a declaration that is bound and typed, or neither: {@link TaskProblem#INPUT} or
	 * 			{@link TaskProblem#OUTPUT}; never {@code null}
	 */
	private record Declared(@Nullable String name,
							@Nullable String moduleName,
							@Nullable String documentName,
							@Nullable String binding,
							@Nullable TaskInputType type,
							@Nonnull String code) {
		// a value
	}

	/**
	 * Checks that an input or output is bound (document and attribute) or typed (type), one only, and resolves a bound
	 * one.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param at the input's or output's path; never {@code null}
	 * @param declared what it declares; never {@code null}
	 * @param element the document of a collection input's items, for its nested inputs; {@code null} otherwise
	 * @param result the problems found so far, added to; never {@code null}
	 * @return what a bound one resolves to, or {@code null} for a typed one or one that did not resolve (reported)
	 */
	private static @Nullable TaskBindings.Target target(@Nonnull Customer customer,
															@Nonnull Module module,
															@Nonnull String at,
															@Nonnull Declared declared,
															@Nullable Document element,
															@Nonnull List<TaskProblem> result) {
		String moduleName = declared.moduleName();
		String documentName = declared.documentName();
		String binding = declared.binding();
		TaskInputType type = declared.type();
		boolean bound = (documentName != null) || (binding != null) || (moduleName != null);
		if (bound && (type != null)) {
			result.add(new TaskProblem(at, declared.code(), declared.name() + " is bound (document and attribute) and typed (type) both: give one"));
		}
		else if (bound) {
			return boundTarget(customer, module, at, moduleName, documentName, binding, element, result);
		}
		else if (type == null) {
			result.add(new TaskProblem(at, declared.code(), declared.name() + " is neither bound (document and attribute) nor typed (type)"));
		}
		return null;
	}

	/**
	 * Checks that a bound input's or output's attribute is one an agent is told of, as {@code AgentDiscovery} describes
	 * attributes: not {@code secret}, and not one whose usage is {@code view}.
	 *
	 * @param at the input's or output's path; never {@code null}
	 * @param attribute its attribute; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 * @return {@code true} if an agent is told of the attribute
	 */
	private static boolean described(@Nonnull String at, @Nonnull Attribute attribute, @Nonnull List<TaskProblem> result) {
		String name = attribute.getName();
		if (attribute.getSensitivity() == Sensitivity.secret) {
			result.add(new TaskProblem(at + AT_ATTRIBUTE, TaskProblem.HIDDEN, name + " is secret, which an agent never reads or sets, so no input or output is bound to it"));
			return false;
		}
		if (attribute.getUsage() == UsageType.view) {
			result.add(new TaskProblem(at + AT_ATTRIBUTE, TaskProblem.HIDDEN, name + " is for views only (usage view), which an agent is never told of, so no input or output is bound to it"));
			return false;
		}
		return true;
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
		boolean collection = (attributeType == AttributeType.collection);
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
				result.add(new TaskProblem(at + AT_ATTRIBUTE, TaskProblem.BINDING, binding + " is an implicit attribute, which is not an input's or an output's"));
				return null;
			}
			return target;
		}
		catch (MetaDataException e) {
			result.add(new TaskProblem(at + AT_ATTRIBUTE, TaskProblem.BINDING, TaskWalker.message(e)));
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
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			literal = null;
		}
		if (literal == null) {
			result.add(new TaskProblem(at, TaskProblem.DEFAULT, value + " is not a literal " + type + " (" + TaskLiterals.FORMATS + "; an association, collection or content takes no default)"));
		}
	}

	/**
	 * Reads a literal of a type: decimals, dates, times, date-times, timestamps and geometries as the runner reads them
	 * ({@link TaskLiterals}).
	 *
	 * @param value the literal; never {@code null}
	 * @param type the type; never {@code null}
	 * @param attribute the bound attribute, or {@code null} for a typed input
	 * @return the value read, or {@code null} if the literal is not one of the type, or the type takes no literal
	 * @throws NumberFormatException if a whole number does not parse
	 */
	private static @Nullable Object literal(@Nonnull String value, @Nonnull AttributeType type, @Nullable Attribute attribute) {
		return switch (type) {
			case text, memo, markup, colour, id -> value;
			case integer -> Integer.valueOf(value);
			case longInteger -> Long.valueOf(value);
			case bool -> ("true".equals(value) || "false".equals(value)) ? Boolean.valueOf(value) : null;
			case enumeration -> isCode(attribute, value) ? value : null;
			default -> TaskLiterals.decode(type, value);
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
			String name = name(at, output::getName, names, result);
			Declared declared = new Declared(name, output.getModule(), output.getDocument(), output.getAttribute(), output.getType(), TaskProblem.OUTPUT);
			TaskBindings.Target target = target(customer, module, at, declared, null, result);
			Attribute attribute = (target == null) ? null : target.attribute();
			if ((attribute != null) && described(at, attribute, result)) {
				outputAttribute(at, attribute, result);
			}
		}
	}

	/**
	 * Checks that a bound output's attribute is one value a run can return: not a collection or an inverse, which the
	 * runner cannot return (a list of records, or records that point at this one).
	 *
	 * @param at the output's path; never {@code null}
	 * @param attribute the output's attribute; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void outputAttribute(@Nonnull String at, @Nonnull Attribute attribute, @Nonnull List<TaskProblem> result) {
		AttributeType type = attribute.getAttributeType();
		if ((type == AttributeType.collection) || (type == AttributeType.inverseOne) || (type == AttributeType.inverseMany)) {
			String kind = (type == AttributeType.collection) ? "a collection" : "an inverse";
			result.add(new TaskProblem(at + AT_ATTRIBUTE,
										TaskProblem.TYPE,
										attribute.getName() + " is " + kind + ", which an output cannot be: a run returns one value for an output, such as a field or an association's bizId"));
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
			// a missing name (a model built in code can lack one, whatever the getter declares) is reported by outputs
			String name = nullable(output::getName);
			if ((name != null) && (! walker.assigns(name))) {
				result.add(new TaskProblem("outputs[" + i + ']' + AT_NAME, TaskProblem.OUTPUT, "No get, find or call of the steps assigns " + name));
			}
			i++;
		}
	}

	/**
	 * Checks an input's or output's name: there (a model built in code may leave it out), not reserved
	 * ({@link TaskWalker#reserved}), and not given before.
	 *
	 * @param at its path; never {@code null}
	 * @param getter the name's getter; never {@code null}
	 * @param names the names given so far, added to; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 * @return the name, or {@code null} (reported) when it is left out
	 */
	private static @Nullable String name(@Nonnull String at, @Nonnull Supplier<String> getter, @Nonnull Set<String> names, @Nonnull List<TaskProblem> result) {
		String name = required(at, "name", getter, result);
		if (name == null) {
			return null;
		}
		String reserved = TaskWalker.reserved(name);
		if (reserved != null) {
			result.add(new TaskProblem(at + AT_NAME, TaskProblem.RESERVED, reserved));
		}
		if (! names.add(name)) {
			result.add(new TaskProblem(at + AT_NAME, TaskProblem.DUPLICATE, name + " is given twice"));
		}
		return name;
	}

	/**
	 * Reads a required attribute, reporting it when it is left out. A file's schema requires the attribute, but a
	 * model built in code bypasses the schema, whatever the getter declares, so the attribute is read as it may be
	 * ({@link #nullable}).
	 *
	 * @param <T> the attribute's type
	 * @param at the element's path; never {@code null}
	 * @param attribute the attribute's name; never {@code null}
	 * @param getter the attribute's getter; never {@code null}
	 * @param result the problems found so far, added to; never {@code null}
	 * @return the attribute's value, or {@code null} (reported) when it is left out
	 */
	static @Nullable <T> T required(@Nonnull String at, @Nonnull String attribute, @Nonnull Supplier<T> getter, @Nonnull List<TaskProblem> result) {
		T value = nullable(getter);
		if (value == null) {
			result.add(new TaskProblem(at + '@' + attribute, TaskProblem.REQUIRED, "The " + attribute + " is required"));
		}
		return value;
	}

	/**
	 * Reads an attribute that a file's schema requires, as a model built in code may leave it: {@code null}, whatever
	 * its getter declares.
	 *
	 * @param <T> the attribute's type
	 * @param getter the attribute's getter; never {@code null}
	 * @return the attribute's value, or {@code null} when it is left out
	 */
	static @Nullable <T> T nullable(@Nonnull Supplier<T> getter) {
		return getter.get();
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
	 * Indicates whether a caller must give an input, the one rule the validator, {@code describeTask}'s schema and a
	 * run apply: never when it has a default; else when it says so; else (it says nothing) when it is bound to a
	 * required attribute. A typed input that says nothing is not required.
	 *
	 * @param input the input; never {@code null}
	 * @param attribute the attribute a bound input is bound to, or {@code null} for a typed input or one that does not
	 * 			resolve
	 * @return {@code true} if the caller must give it
	 */
	public static boolean isRequired(@Nonnull TaskInput input, @Nullable Attribute attribute) {
		if (input.getDefault() != null) {
			return false;
		}
		Boolean required = input.getRequired();
		if (required != null) {
			return required.booleanValue();
		}
		return (attribute != null) && attribute.isRequired();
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

	/**
	 * Checks that a surfaced file task makes a valid MCP tool name, {@code <module>_<Name>} (P7 (c),
	 * {@link #isValidToolName}). A stored task is never surfaced, which {@link #implementation} checks, and a task with
	 * no name is reported as such already, so neither is checked here.
	 *
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @param name the task's name, or {@code null} when it has none
	 * @param stored whether the task is stored
	 * @param result the problems found so far, added to; never {@code null}
	 */
	private static void surfacedToolName(@Nonnull Module module,
											@Nonnull TaskMetaData task,
											@Nullable String name,
											boolean stored,
											@Nonnull List<TaskProblem> result) {
		if (stored || (name == null) || (task.getSurface() == null)) {
			return;
		}
		String moduleName = module.getName();
		if (! isValidToolName(moduleName, name)) {
			result.add(new TaskProblem(TASK + "@surface",
										TaskProblem.SURFACE_NAME,
										"The surfaced task's tool name " + moduleName + '_' + name + " is not valid: at most 128 ASCII letters, " +
											"digits and underscores, with no underscore in the task's name"));
		}
	}

	/**
	 * Indicates whether a surfaced task makes a valid MCP tool name, {@code <module>_<Name>}: at most 128 characters,
	 * each an ASCII letter, digit or underscore (within what the MCP revisions 2025-11-25 and 2026-07-28 say a tool name
	 * should use: letters, digits, underscore, hyphen and dot), with no underscore in the task's name, so that the last
	 * underscore of a tool name parts its module from its task and no two surfaced tasks make one name. The agent service
	 * applies the same rule when it lists the surfaced tasks, so that a task past a skipped build check fails loudly.
	 *
	 * <p>Complexity: O(n) time in the tool name's length.
	 *
	 * @param moduleName the task's module's name; never {@code null}
	 * @param taskName the task's name; never {@code null}
	 * @return {@code true} if the tool name is valid
	 */
	public static boolean isValidToolName(@Nonnull String moduleName, @Nonnull String taskName) {
		String toolName = moduleName + '_' + taskName;
		int length = toolName.length();
		boolean result = (taskName.indexOf('_') < 0) && (length <= 128);
		for (int i = 0; result && (i < length); i++) {
			char c = toolName.charAt(i);
			result = ((c >= 'a') && (c <= 'z')) || ((c >= 'A') && (c <= 'Z')) || ((c >= '0') && (c <= '9')) || (c == '_');
		}
		return result;
	}
}
