package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.agent.TaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskHold;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent service's catalogue tools, {@value AgentToolNames#SEARCH_TASKS} and {@value AgentToolNames#DESCRIBE_TASK},
 * and {@value AgentToolNames#DESCRIBE_SYSTEM}'s {@value AgentToolNames#TASKS_KEY}, over the one task catalogue the
 * tools and the runner share.
 *
 * <p>Threading: thread-safe; it keeps no state beyond the catalogue, which keeps none.
 */
final class AgentTasks {
	/** The whole catalogue: the file tasks, the customer's overrides of them and the saved tasks. */
	private static final WholeTaskCatalogue WHOLE = new WholeTaskCatalogue();
	/** The catalogue the tools and the runner read: the whole catalogue. */
	static final TaskCatalogue CATALOGUE = WHOLE;

	/** The path of a problem of the task as a whole, as the validator writes it. */
	private static final String TASK = "task";

	/**
	 * Prevents instances: the tools are static.
	 */
	private AgentTasks() {
		// static
	}

	/**
	 * Answers {@value AgentToolNames#SEARCH_TASKS}: a page of the tasks the user can run, optionally those whose title or
	 * description contains a text (ignoring case), of a module, or of at most an effect, in the catalogue's order.
	 *
	 * <p>Complexity: O(t) time, where t is the number of tasks of the customer's modules.
	 *
	 * @param user the user the agent acts for; never {@code null}
	 * @param arguments {@code text}, {@code module}, {@code effect}, {@code start} and {@code limit}, all optional;
	 * 			never {@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a text shorter or longer than allowed, an effect that is
	 * 			not one, a start or limit out of range, or other arguments
	 */
	static @Nonnull Map<String, Object> searchTasks(@Nonnull User user, @Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments,
											AgentToolNames.TEXT_KEY,
											AgentToolNames.MODULE_KEY,
											AgentToolNames.EFFECT_KEY,
											AgentToolNames.START_KEY,
											AgentToolNames.LIMIT_KEY);
		String text = AgentTools.optionalString(arguments, AgentToolNames.TEXT_KEY);
		if (text != null) {
			int length = text.length();
			if ((length < AgentToolNames.MIN_SEARCH_TEXT) || (length > AgentToolNames.MAX_SEARCH_TEXT)) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
										"The text must be from " + AgentToolNames.MIN_SEARCH_TEXT + " to " + AgentToolNames.MAX_SEARCH_TEXT + " characters");
			}
		}
		String module = AgentTools.optionalString(arguments, AgentToolNames.MODULE_KEY);
		String effectName = AgentTools.optionalString(arguments, AgentToolNames.EFFECT_KEY);
		TaskEffect effect = null;
		if (effectName != null) {
			try {
				effect = TaskEffect.valueOf(effectName);
			}
			catch (@SuppressWarnings("unused") IllegalArgumentException e) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The effect " + effectName + " is not one of " + effectNames());
			}
		}
		int start = AgentTools.integer(arguments, AgentToolNames.START_KEY, 0, 0, Integer.MAX_VALUE);
		int limit = AgentTools.integer(arguments, AgentToolNames.LIMIT_KEY, AgentToolNames.DEFAULT_TASKS_LIMIT, 1, AgentToolNames.MAX_TASKS_LIMIT);

		List<TaskEntry> entries = CATALOGUE.search(user, text, module, effect);
		int total = entries.size();
		int from = Math.min(start, total);
		int to = (int) Math.min((long) from + limit, total);
		List<Map<String, Object>> tasks = new ArrayList<>(to - from);
		for (TaskEntry entry : entries.subList(from, to)) {
			Map<String, Object> task = new LinkedHashMap<>(8);
			task.put(AgentToolNames.TASK_KEY, entry.key());
			task.put(AgentToolNames.TITLE_KEY, entry.title());
			task.put(AgentToolNames.SUMMARY_KEY, entry.summary());
			task.put(AgentToolNames.STORE_KEY, entry.store().name());
			putOwner(entry, task);
			task.put(AgentToolNames.EFFECT_KEY, entry.effect().name());
			task.put(AgentToolNames.CONFIRM_KEY, entry.confirm().name());
			if (entry.task() instanceof UnreadableTask) {
				task.put(AgentToolNames.INVALID_KEY, Boolean.TRUE);
			}
			tasks.add(task);
		}
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.TASKS_KEY, tasks);
		result.put(AgentToolNames.START_KEY, Integer.valueOf(start));
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(limit));
		result.put(AgentToolNames.TOTAL_TASKS_KEY, Integer.valueOf(total));
		result.put(AgentToolNames.MORE_KEY, Boolean.valueOf(to < total));
		return result;
	}

	/**
	 * Puts a saved task's owner's user name in a task's result, for display beside its key; a file task and an override
	 * have none.
	 *
	 * @param entry the task; never {@code null}
	 * @param result the result to put it in; never {@code null}
	 */
	private static void putOwner(@Nonnull TaskEntry entry, @Nonnull Map<String, Object> result) {
		String owner = entry.owner();
		if (owner != null) {
			result.put(AgentToolNames.OWNER_KEY, owner);
		}
	}

	/**
	 * Returns the effects' names, in order, for a refusal's message and the tools' schemas.
	 *
	 * @return the names; never {@code null}
	 */
	static @Nonnull List<String> effectNames() {
		TaskEffect[] effects = TaskEffect.values();
		List<String> result = new ArrayList<>(effects.length);
		for (TaskEffect effect : effects) {
			result.add(effect.name());
		}
		return result;
	}

	/**
	 * Answers {@value AgentToolNames#DESCRIBE_TASK}: a task the user can run, with its contract as JSON Schema
	 * ({@link AttributeSchemas}), the view confirm texts and holds its steps can meet (the validator's scan, reading
	 * Java actions' policies), and, for a task with problems ({@link #check}), its problems under
	 * {@value AgentToolNames#INVALID_KEY}, which a run refuses {@code taskInvalid}; such a task's schemas are drawn
	 * leniently (an input that does not resolve allows anything), and its confirms and holds are empty unless only the
	 * policies of its Java actions made it invalid, as a task that does not validate cannot be scanned.
	 * {@value AgentToolNames#SCANNED_KEY} says whether the lists are the scan's: {@code false} for a task not scanned, a
	 * Java task and a task that calls one ({@link TaskScan#scanned()}).
	 *
	 * <p>Complexity: the validator's and the scan's, O(s) in the task's statements, plus O(i) in its inputs and outputs.
	 *
	 * @param user the user the agent acts for; never {@code null}
	 * @param arguments {@code task}; never {@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} for a task that is unknown or not the user's to see;
	 * 			{@value AgentRefusal#BAD_REQUEST} for a missing task or other arguments
	 */
	static @Nonnull Map<String, Object> describeTask(@Nonnull User user, @Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.TASK_KEY);
		String key = AgentTools.requiredString(arguments, AgentToolNames.TASK_KEY);
		TaskEntry entry = find(user, key);
		TaskMetaData task = entry.task();
		Customer customer = user.getCustomer();
		String moduleName = entry.module();
		Checked checked = check(customer, entry);
		List<TaskProblem> problems = checked.problems();
		boolean invalid = ! problems.isEmpty();

		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(AgentToolNames.TASK_KEY, entry.key());
		result.put(AgentToolNames.TITLE_KEY, entry.title());
		result.put(AgentToolNames.DESCRIPTION_KEY, task.getDescription());
		result.put(AgentToolNames.EXAMPLES_KEY, List.copyOf(task.getExamples()));
		result.put(AgentToolNames.STORE_KEY, entry.store().name());
		putOwner(entry, result);
		result.put(AgentToolNames.EFFECT_KEY, entry.effect().name());
		result.put(AgentToolNames.CONFIRM_KEY, entry.confirm().name());
		result.put(AgentToolNames.INPUTS_KEY, AttributeSchemas.inputs(user, moduleName, task.getInputs(), invalid));
		result.put(AgentToolNames.OUTPUTS_KEY, AttributeSchemas.outputs(user, moduleName, task.getOutputs(), invalid));
		List<String> confirms = List.of();
		List<Map<String, Object>> holds = new ArrayList<>();
		boolean scanned = false;
		TaskScan scan = checked.scan();
		if (scan != null) {
			scanned = scan.scanned();
			confirms = List.copyOf(scan.confirms());
			for (TaskHold hold : scan.holds()) {
				Map<String, Object> entryHold = new LinkedHashMap<>(4);
				entryHold.put(AgentToolNames.KIND_KEY, hold.kind().name());
				entryHold.put(AgentToolNames.NAME_KEY, hold.name());
				holds.add(entryHold);
			}
		}
		result.put(AgentToolNames.CONFIRMS_KEY, confirms);
		result.put(AgentToolNames.HOLDS_KEY, holds);
		result.put(AgentToolNames.SCANNED_KEY, Boolean.valueOf(scanned));
		if (invalid) {
			result.put(AgentToolNames.INVALID_KEY, problems(problems));
		}
		return result;
	}

	/**
	 * A task's problems as a run, a {@code call} and {@code describeTask} find them, and its scan with Java actions'
	 * policies read when it was scanned.
	 *
	 * @param problems the problems; never {@code null}, and empty for a task that may run
	 * @param scan the scan, or {@code null} for a task that did not validate, so was not scanned
	 */
	record Checked(@Nonnull List<TaskProblem> problems, @Nullable TaskScan scan) {}

	/**
	 * Finds a task's problems, the one check before a run, a {@code call} and in {@code describeTask}: a catalogue's
	 * stand-in ({@link UnreadableTask}) has its own problem (for a definition that cannot be read, a
	 * {@value TaskProblem#LOAD} problem saying only that, the log having why; for a stored task whose module is gone, a
	 * {@value TaskProblem#MODULE} problem); else the validator's problems; else, for a task
	 * with steps, the problems of its scan with the policies of Java actions read ({@code TaskValidator.scan(..., true)}),
	 * which the validator does not read: an effect beyond the declared one, and an effect of deletes or more in a task
	 * not confirmed {@code human} (a hold always raises the effect so far: a human action's to external); so that a task
	 * that would reach a human Java action is refused before any step.
	 *
	 * <p>Complexity: the validator's and the scan's, O(s) in the task's statements and its callees'.
	 *
	 * @param customer the customer; never {@code null}
	 * @param entry the task; never {@code null}
	 * @return the problems and the scan; never {@code null}
	 */
	static @Nonnull Checked check(@Nonnull Customer customer, @Nonnull TaskEntry entry) {
		TaskMetaData task = entry.task();
		if (task instanceof UnreadableTask unreadable) {
			return new Checked(List.of(new TaskProblem(TASK, unreadable.getProblemCode(), unreadable.getProblemMessage())), null);
		}
		// a stored task of a module the customer no longer has is an UnreadableTask, which the catalogue makes
		Module module = customer.getModule(entry.module());
		List<TaskProblem> problems = new ArrayList<>(TaskValidator.validate(customer, module, task, entry.store()));
		String name = entry.name();
		String taskName = task.getName();
		if (! name.equals(taskName)) {
			// a stored row whose name is not its XML's, which only a write past its Bizlet (a restore) can make
			problems.add(0, new TaskProblem(TASK + "@name", StoredTasks.NAME_PROBLEM, "The task's name is " + taskName + ", not " + name));
		}
		if (! problems.isEmpty()) {
			return new Checked(problems, null);
		}
		TaskScan scan = TaskValidator.scan(customer, module, task, true);
		return new Checked((task.getSteps() == null) ? List.of() : javaActionProblems(task, scan), scan);
	}

	/**
	 * Finds the problems that reading Java actions' policies adds to a task that validates, as the validator's own
	 * effect and confirm rules would find them (the confirm texts a stored task meets are the views', which the
	 * validator reads already).
	 *
	 * @param task the task, which has steps; never {@code null}
	 * @param scan its scan with Java actions' policies read; never {@code null}
	 * @return the problems; never {@code null}
	 */
	private static @Nonnull List<TaskProblem> javaActionProblems(@Nonnull TaskMetaData task, @Nonnull TaskScan scan) {
		List<TaskProblem> result = new ArrayList<>(2);
		TaskEffect declared = task.getEffect();
		TaskEffect derived = scan.effect();
		if (declared.compareTo(derived) < 0) {
			result.add(new TaskProblem(TASK + "@effect",
										TaskProblem.EFFECT,
										"The steps can have the effect " + derived + " through the policy of a Java action, more than the declared " + declared));
		}
		TaskEffect effect = (declared.compareTo(derived) < 0) ? derived : declared;
		if ((task.getConfirm() != TaskConfirm.human) && (effect.compareTo(TaskEffect.deletes) >= 0)) {
			result.add(new TaskProblem(TASK + "@confirm",
										TaskProblem.CONFIRM,
										"A task whose effect is " + effect + " through the policy of a Java action needs confirm=\"human\""));
		}
		return result;
	}

	/**
	 * Returns a validator's problems as a result or refusal lists them: each its path, code and message.
	 *
	 * @param problems the problems; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Map<String, Object>> problems(@Nonnull List<TaskProblem> problems) {
		List<Map<String, Object>> result = new ArrayList<>(problems.size());
		for (TaskProblem problem : problems) {
			Map<String, Object> entry = new LinkedHashMap<>(4);
			entry.put(AgentToolNames.PATH_KEY, problem.path());
			entry.put(AgentToolNames.CODE_KEY, problem.code());
			entry.put(AgentToolNames.MESSAGE_KEY, problem.message());
			result.add(entry);
		}
		return result;
	}

	/**
	 * Returns the task of a key that the user can see.
	 *
	 * @param user the user; never {@code null}
	 * @param key the task's key; never {@code null}
	 * @return the catalogue's entry; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} for a task that is unknown or not the user's to see
	 */
	static @Nonnull TaskEntry find(@Nonnull User user, @Nonnull String key) {
		TaskEntry result = CATALOGUE.find(user, key);
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no task " + key);
		}
		return result;
	}

	/**
	 * Returns {@value AgentToolNames#DESCRIBE_SYSTEM}'s {@value AgentToolNames#TASKS_KEY}: the first
	 * {@value AgentToolNames#MAX_SYSTEM_TASKS} tasks the user can run, each its key and summary, in the catalogue's
	 * order.
	 *
	 * @param user the user; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Map<String, Object>> systemTasks(@Nonnull User user) {
		List<TaskEntry> entries = WHOLE.search(user, null, null, null, AgentToolNames.MAX_SYSTEM_TASKS);
		int size = Math.min(entries.size(), AgentToolNames.MAX_SYSTEM_TASKS);
		List<Map<String, Object>> result = new ArrayList<>(size);
		for (TaskEntry entry : entries.subList(0, size)) {
			Map<String, Object> task = new LinkedHashMap<>(4);
			task.put(AgentToolNames.TASK_KEY, entry.key());
			task.put(AgentToolNames.SUMMARY_KEY, entry.summary());
			result.add(task);
		}
		return result;
	}
}
