package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Builds a task draft from the steps of a session or a script (R5.2's deterministic part): the steps a draft keeps,
 * statements for the calls, values classified against what the answers showed, {@code find} for references, rows as
 * {@code find} with {@code <where>}, same-shaped groups folded into {@code forEach}, the effect and confirmation
 * derived, the saver's own identity replaced by {@code {USERID}}-style expressions, never a literal bizId or a
 * {@code personal} value as a constant; with the decisions and the steps it could not carry.
 *
 * <p>The SAIL converter (S8) calls it with calls it derives from a script, not answered: the steps that read evidence
 * from an answer (a value the field already showed, a value the application worked out, a value the agent copied)
 * find none, so every value is a candidate input and every record is found by the text that chose it.
 *
 * <p>The task's module is the module of the first call that names one (else the module of the first task a
 * {@code runTask} ran); its effect is the validator's scan of its steps; it is confirmed {@code human} when a person
 * confirmed a call, the agent confirmed a view's confirmation text, the steps can delete or reach outside, or they meet
 * a confirmation text; {@code preview} when everything after its first commit is a {@code save}, {@code ok},
 * {@code get} or {@code zoomOut} (so a preview shows all it changes); else {@code none}, which is a decision. The
 * problems the validator finds for a {@code saved} task, but the {@code <unresolved>} ones (listed apart), are
 * decisions.
 *
 * <p>Threading: stateless.
 */
public final class TaskDraftBuilder {
	/** The decision {@value}: the task's inputs. */
	static final String INPUTS_DECISION = "inputs";
	/** The decision {@value}: how the task is confirmed. */
	static final String CONFIRM_DECISION = "confirm";
	/** The decision {@value}: a problem the validator finds. */
	static final String PROBLEM_DECISION = "problem";
	/** The decision {@value}: what the task does if a step fails. */
	static final String ON_FAILURE_DECISION = "onFailure";

	/**
	 * A draft with what a replay of it needs.
	 *
	 * @param draft the draft; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param values the session's value of each input, by name, as the tools sent it (a collection's a list of its
	 * 			items, each by column name; a content input's the file's name, type, size and hash only); never
	 * 			{@code null}
	 * @param personal the names of the inputs whose values are {@code personal} or stricter; never {@code null}
	 * @param scan the scan of the task's steps, which says whether they make a view's handlers run a server action, or
	 * 			call a task that cannot be scanned; never {@code null}
	 */
	public record Built(@Nonnull TaskDraft draft,
						@Nonnull String module,
						@Nonnull Map<String, Object> values,
						@Nonnull Set<String> personal,
						@Nonnull TaskScan scan) {
	}

	/**
	 * Prevents instances.
	 */
	private TaskDraftBuilder() {
	}

	/**
	 * Indicates whether a tool only reads, so that a task has nothing to repeat for its call.
	 *
	 * @param tool the tool's name; never {@code null}
	 * @return {@code true} if it does
	 */
	public static boolean onlyReads(@Nonnull String tool) {
		return DraftReader.READ_TOOLS.contains(tool);
	}

	/**
	 * Builds a draft.
	 *
	 * @param customer the customer whose metadata types the values and finds the documents; never {@code null}
	 * @param saver the user the draft is for, whose own identity is replaced by expressions, or {@code null} when there
	 * 			is none (a script's conversion)
	 * @param name the task's name, or {@code null} for one the builder derives
	 * @param steps the steps, in order; never {@code null}
	 * @return the draft; never {@code null}
	 * @throws IllegalArgumentException if there are no steps, they are not in increasing sequence order, or no call
	 * 			names a module
	 */
	public static @Nonnull TaskDraft build(@Nonnull Customer customer,
											@Nullable User saver,
											@Nullable String name,
											@Nonnull List<DraftStep> steps) {
		return draft(customer, saver, name, steps).draft();
	}

	/**
	 * Builds a draft, with the session's input values and the task's module for a replay of it.
	 *
	 * @param customer the customer whose metadata types the values and finds the documents; never {@code null}
	 * @param saver the user the draft is for, or {@code null}
	 * @param name the task's name, or {@code null} for one the builder derives
	 * @param steps the steps, in order; never {@code null}
	 * @return the draft and its replay's parts; never {@code null}
	 * @throws IllegalArgumentException as {@link #build} says
	 */
	public static @Nonnull Built draft(@Nonnull Customer customer,
										@Nullable User saver,
										@Nullable String name,
										@Nonnull List<DraftStep> steps) {
		check(steps);
		String moduleName = moduleOf(steps);
		Module module = customer.getModule(moduleName);

		DraftReader reader = new DraftReader(customer, saver);
		reader.read(steps);
		List<DraftOp> ops = new DraftFolder(customer, reader).fold(reader.ops);

		TaskMetaData task = new TaskMetaData();
		String documentName = documentOf(ops);
		DraftWriter writer = new DraftWriter(moduleName, reader.variables);
		writer.write(task, ops);
		task.setEffect(TaskEffect.reads);
		task.setConfirm(TaskConfirm.none);
		TaskScan scan = TaskValidator.scan(customer, module, task, true);
		TaskEffect effect = scan.effect();
		task.setEffect(effect);
		String taskName = (name == null) ? name(effect, documentName) : name;
		task.setName(taskName);
		List<String> inputNames = writer.inputNames();
		task.setDescription(description(effect, documentName, inputNames));
		int count = steps.size();
		// a draft for no saver is a script's conversion, which draftTask did not make
		task.setDocumentation("Drafted " + ((saver == null) ? "" : "by " + AgentToolNames.DRAFT_TASK + " ") + "from " + count + " step" +
								((count == 1) ? "" : "s") + ": review its decisions before it is saved.");

		List<DraftDecision> decisions = new ArrayList<>(reader.decisions);
		confirm(task, reader.human, scan, ops, decisions);
		inputs(inputNames, writer.personal, decisions);
		decisions.add(nameDecision(taskName, moduleName, name == null));
		if (documentName != null) {
			decisions.add(new DraftDecision(ON_FAILURE_DECISION,
											"Should a step fail, the records the run opened are closed, and what it saved stays saved: add " +
												"<onFailure> steps if the task should do more",
											List.of()));
		}
		for (TaskProblem problem : TaskValidator.validate(customer, module, task, TaskStore.saved)) {
			String code = problem.code();
			if (! TaskProblem.UNRESOLVED.equals(code)) {
				decisions.add(new DraftDecision(PROBLEM_DECISION,
												"As drafted, it would not save: " + problem.path() + " (" + code + "): " + problem.message(),
												List.of()));
			}
		}
		String xml = XMLMetaData.marshalTask(task, false);
		TaskDraft draft = new TaskDraft(task, xml, decisions, reader.unresolved);
		return new Built(draft, moduleName, writer.values, writer.personal, scan);
	}

	/**
	 * Checks the steps: there are some, in increasing sequence order.
	 *
	 * @param steps the steps; never {@code null}
	 * @throws IllegalArgumentException if they are not
	 */
	private static void check(@Nonnull List<DraftStep> steps) {
		if (steps.isEmpty()) {
			throw new IllegalArgumentException("There are no steps to draft a task from");
		}
		int last = 0;
		for (DraftStep step : steps) {
			int sequence = step.sequence();
			if (sequence <= last) {
				throw new IllegalArgumentException("Step " + sequence + " comes after step " + last + ": steps are in increasing sequence order");
			}
			last = sequence;
		}
	}

	/**
	 * Returns the task's module: the first call's that names one, else the module of the first task a
	 * {@code runTask} ran.
	 *
	 * @param steps the steps; never {@code null}
	 * @return the module's name; never {@code null}
	 * @throws IllegalArgumentException if no call names a module
	 */
	private static @Nonnull String moduleOf(@Nonnull List<DraftStep> steps) {
		for (DraftStep step : steps) {
			if ((step instanceof DraftCall call) && (call.refusal() == null)) {
				String module = moduleOf(call);
				if (module != null) {
					return module;
				}
			}
		}
		throw new IllegalArgumentException("No step names a module to draft a task in");
	}

	/**
	 * Returns the module a call names: its own, else the module of the surfaced task's tool it called, else the module of
	 * the file task a {@code runTask} ran.
	 *
	 * @param call the call; never {@code null}
	 * @return the module's name, or {@code null} when the call names none
	 */
	private static @Nullable String moduleOf(@Nonnull DraftCall call) {
		String result = call.module();
		String tool = call.tool();
		if (result == null) {
			result = DraftReader.surfacedModule(tool);
		}
		if (result == null) {
			String task = DraftReader.text(call.arguments().get(AgentToolNames.TASK_KEY));
			if ((task != null) && AgentToolNames.RUN_TASK.equals(tool)) {
				int dot = task.indexOf('.');
				if ((dot > 0) && (task.indexOf(':') < 0)) {
					result = task.substring(0, dot);
				}
			}
		}
		return result;
	}

	/**
	 * Returns the document the task works on: the first {@code new}'s or {@code open}'s.
	 *
	 * @param ops the statements; never {@code null}
	 * @return the document's name, or {@code null} when the task opens none
	 */
	private static @Nullable String documentOf(@Nonnull List<DraftOp> ops) {
		for (DraftOp op : ops) {
			if (DraftOp.NEW.equals(op.kind) || DraftOp.OPEN.equals(op.kind)) {
				return op.attributes.get(DraftOp.DOCUMENT_ATTRIBUTE);
			}
		}
		return null;
	}

	/**
	 * Returns the verb of an effect, such as {@code Create}.
	 *
	 * @param effect the effect; never {@code null}
	 * @return the verb; never {@code null}
	 */
	private static @Nonnull String verb(@Nonnull TaskEffect effect) {
		switch (effect) {
			case reads:
				return "Read";
			case creates:
				return "Create";
			case updates:
				return "Update";
			case deletes:
				return "Delete";
			default:
				return "Run";
		}
	}

	/**
	 * Returns a task name from its effect and document, such as {@code CreateAgentFixture}.
	 *
	 * @param effect the effect; never {@code null}
	 * @param document the document, or {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String name(@Nonnull TaskEffect effect, @Nullable String document) {
		return verb(effect) + ((document == null) ? "Steps" : document);
	}

	/**
	 * Returns the decision on the task's name: one the builder derived is to be renamed, and either's description edited.
	 *
	 * @param taskName the task's name; never {@code null}
	 * @param moduleName its module; never {@code null}
	 * @param derived whether the builder derived the name
	 * @return the decision; never {@code null}
	 */
	private static @Nonnull DraftDecision nameDecision(@Nonnull String taskName, @Nonnull String moduleName, boolean derived) {
		return new DraftDecision(DraftReader.NAME_DECISION,
									"The task is called " + taskName + " in module " + moduleName +
										(derived ?
											": rename it, and edit its description, before it is saved (a saved task's name is a letter then " +
												"letters, digits and underscores, unique among your tasks of the module)" :
											": edit its description before it is saved"),
									List.of());
	}

	/**
	 * Returns a task's description from its effect, document and inputs, such as
	 * {@code Creates AgentFixture from kind, amount.}.
	 *
	 * @param effect the effect; never {@code null}
	 * @param document the document, or {@code null}
	 * @param inputs the inputs' names; never {@code null}
	 * @return the description; never {@code null}
	 */
	private static @Nonnull String description(@Nonnull TaskEffect effect, @Nullable String document, @Nonnull List<String> inputs) {
		String what = (document == null) ? "the session's steps" : document;
		return verb(effect) + "s " + what + (inputs.isEmpty() ? "" : " from " + String.join(", ", inputs)) + '.';
	}

	/**
	 * Sets how the task is confirmed, with a decision saying why.
	 *
	 * @param task the task; never {@code null}
	 * @param human whether a call needs the person to confirm the task
	 * @param scan the scan of its steps; never {@code null}
	 * @param ops the statements; never {@code null}
	 * @param decisions the decisions, added to; never {@code null}
	 */
	private static void confirm(@Nonnull TaskMetaData task,
								boolean human,
								@Nonnull TaskScan scan,
								@Nonnull List<DraftOp> ops,
								@Nonnull List<DraftDecision> decisions) {
		TaskEffect effect = scan.effect();
		TaskConfirm confirm;
		String why;
		if (human || (effect.compareTo(TaskEffect.deletes) >= 0) || (! scan.confirms().isEmpty()) || (! scan.holds().isEmpty())) {
			confirm = TaskConfirm.human;
			why = "a person confirms each run (a person confirmed a step, the steps can delete or reach outside, or they meet a " +
					"confirmation text, which a saved task may not confirm itself)";
		}
		else if (effect == TaskEffect.reads) {
			confirm = TaskConfirm.none;
			why = "it changes nothing";
		}
		else if (commitsLast(ops)) {
			confirm = TaskConfirm.preview;
			why = "a run stops before its first commit and shows what it would save, and everything after that commit only saves, " +
					"so the preview shows all it changes";
		}
		else {
			confirm = TaskConfirm.none;
			why = "it commits before steps that change more, so a preview would not show all it changes: a run is not " +
					"confirmed; reorder the steps so every save is last to confirm it preview, or confirm it human";
		}
		task.setConfirm(confirm);
		decisions.add(new DraftDecision(CONFIRM_DECISION, "The task is confirmed " + confirm + ": " + why, List.of()));
	}

	/**
	 * Indicates whether everything after the first commit is a {@code save}, {@code ok}, {@code get} or
	 * {@code zoomOut}, and the first commit is a {@code save} or {@code ok}.
	 *
	 * @param ops the statements; never {@code null}
	 * @return {@code true} if it is (and there is a commit)
	 */
	private static boolean commitsLast(@Nonnull List<DraftOp> ops) {
		boolean committed = false;
		for (DraftOp op : ops) {
			String kind = op.kind;
			boolean saves = DraftOp.SAVE.equals(kind) || DraftOp.OK.equals(kind);
			if (committed) {
				if (! (saves || DraftOp.GET.equals(kind) || DraftOp.ZOOM_OUT.equals(kind))) {
					return false;
				}
			}
			else if (op.commits() || commitsIn(op.body)) {
				if (! saves) {
					return false;
				}
				committed = true;
			}
		}
		return committed;
	}

	/**
	 * Indicates whether statements commit.
	 *
	 * @param ops the statements; never {@code null}
	 * @return {@code true} if one does
	 */
	private static boolean commitsIn(@Nonnull List<DraftOp> ops) {
		for (DraftOp op : ops) {
			if (op.commits() || commitsIn(op.body)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Adds the decision on the task's inputs.
	 *
	 * @param names the inputs' names; never {@code null}
	 * @param personal the names of those that hold personal data; never {@code null}
	 * @param decisions the decisions, added to; never {@code null}
	 */
	private static void inputs(@Nonnull List<String> names, @Nonnull Set<String> personal, @Nonnull List<DraftDecision> decisions) {
		if (names.isEmpty()) {
			return;
		}
		StringBuilder message = new StringBuilder(256);
		message.append("Each value the session typed is an input: ").append(String.join(", ", names))
				.append(". Make one a constant by writing the value in place of its {el:...} and removing the input, if every run ")
				.append("should use it");
		if (! personal.isEmpty()) {
			message.append("; never ").append(String.join(", ", personal)).append(", which hold personal data");
		}
		message.append("; set required=\"false\" on any a run may leave out");
		decisions.add(new DraftDecision(INPUTS_DECISION, message.toString(), List.of()));
	}
}
