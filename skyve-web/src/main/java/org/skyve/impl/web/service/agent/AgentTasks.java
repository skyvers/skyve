package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.agent.TaskCatalogue;
import org.skyve.agent.TaskEntry;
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

/**
 * The agent service's catalogue tools, {@value AgentToolNames#SEARCH_TASKS} and {@value AgentToolNames#DESCRIBE_TASK},
 * and {@value AgentToolNames#DESCRIBE_SYSTEM}'s {@value AgentToolNames#TASKS_KEY}, over the one task catalogue the
 * tools and the runner share.
 *
 * <p>Threading: thread-safe; it keeps no state beyond the catalogue, which keeps none.
 */
final class AgentTasks {
	/** The catalogue the tools and the runner read: file tasks in 3a. */
	static final TaskCatalogue CATALOGUE = new FileTaskCatalogue();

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
			task.put(AgentToolNames.EFFECT_KEY, entry.effect().name());
			task.put(AgentToolNames.CONFIRM_KEY, entry.confirm().name());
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
	 * Java actions' policies), and, for a task that does not validate, its problems under
	 * {@value AgentToolNames#INVALID_KEY}, which a run refuses {@code taskInvalid}; such a task's schemas are drawn
	 * leniently (an input that does not resolve allows anything) and its confirms and holds are empty, as a task that
	 * does not validate cannot be scanned. {@value AgentToolNames#SCANNED_KEY} says whether the lists are the scan's:
	 * {@code false} for such a task, a Java task and a task that calls one ({@link TaskScan#scanned()}).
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
		Module module = customer.getModule(moduleName);
		List<TaskProblem> problems = TaskValidator.validate(customer, module, task, entry.store());
		boolean invalid = ! problems.isEmpty();

		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(AgentToolNames.TASK_KEY, entry.key());
		result.put(AgentToolNames.TITLE_KEY, entry.title());
		result.put(AgentToolNames.DESCRIPTION_KEY, task.getDescription());
		result.put(AgentToolNames.EXAMPLES_KEY, List.copyOf(task.getExamples()));
		result.put(AgentToolNames.STORE_KEY, entry.store().name());
		result.put(AgentToolNames.EFFECT_KEY, entry.effect().name());
		result.put(AgentToolNames.CONFIRM_KEY, entry.confirm().name());
		result.put(AgentToolNames.INPUTS_KEY, AttributeSchemas.inputs(customer, moduleName, task.getInputs(), invalid));
		result.put(AgentToolNames.OUTPUTS_KEY, AttributeSchemas.outputs(customer, moduleName, task.getOutputs(), invalid));
		List<String> confirms = List.of();
		List<Map<String, Object>> holds = new ArrayList<>();
		boolean scanned = false;
		if (! invalid) {
			TaskScan scan = TaskValidator.scan(customer, module, task, true);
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
	 * {@value AgentToolNames#MAX_SYSTEM_TASKS} tasks the user can run, each its key and summary, file tasks first (all
	 * of them, in 3a).
	 *
	 * @param user the user; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Map<String, Object>> systemTasks(@Nonnull User user) {
		List<TaskEntry> entries = CATALOGUE.search(user, null, null, null);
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
