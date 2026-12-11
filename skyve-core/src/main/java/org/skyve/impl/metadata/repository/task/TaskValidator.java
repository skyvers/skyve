package org.skyve.impl.metadata.repository.task;

import java.util.List;

import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;

/**
 * Validates a task against the metadata of a customer, and scans what its steps can reach: one validator for every
 * store and every point (decision 12: {@code generateDomain}, the stored-task editor, startup and before a run), and
 * for behaviour action files through the same walker (P6).
 *
 * <p>Stub until stream S3 ({@code 3a-validator}): {@link #validate} finds no problem and {@link #scan} answers the
 * declared effect with nothing to confirm or hold.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class TaskValidator {
	/**
	 * Prevents construction: the validator is static.
	 */
	private TaskValidator() {
		// static
	}

	/**
	 * Validates a task as the customer's metadata resolves it: the contract, the inputs and outputs, the roles, every
	 * statement's documents, bindings, actions and expressions (with their types), the effect, {@code call} cycles,
	 * and the rules of the task's store (P18).
	 *
	 * <p>Stub until stream S3: answers no problem.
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
		return List.of();
	}

	/**
	 * Scans what a task's steps can reach: the derived effect, the view confirm texts and the holds, walking each
	 * statement and the server handlers of the {@code agent} UX/UI view's widgets it touches (P10).
	 *
	 * <p>Stub until stream S3: answers the task's declared effect with nothing to confirm or hold.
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
		return new TaskScan(task.getEffect(), List.of(), List.of());
	}
}
