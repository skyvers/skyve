package org.skyve.impl.metadata.repository.task;

import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * What a task's steps can reach, as the task validator's scan finds it: the derived effect, the view confirm texts the
 * steps can meet, the holds a person must confirm, and whether a view handler the steps trigger runs a server action.
 * {@code describeTask} answers it.
 *
 * <p>A Java task cannot be scanned: its scan is the declared effect with nothing listed, and {@link #scanned()} is
 * {@code false}, so that a caller never takes its empty lists for "nothing to confirm".
 *
 * <p>Threading: immutable when its lists are (the scan makes them unmodifiable).
 *
 * @param effect the effect the steps derive, which the declared effect must be at least; for a task that is not
 * 			scanned, the declared effect; never {@code null}
 * @param confirms the view confirm texts the steps can meet, in the order first met; never {@code null}
 * @param holds what the steps can reach that a person must confirm, in the order first met; never {@code null}
 * @param scanned {@code true} when the steps were scanned; {@code false} for a Java task (or one calling a Java task),
 * 			whose class can reach anything
 * @param handlerActions {@code true} when a statement the steps (or a callee's) can reach may make a view's handlers
 * 			run a server action, whatever its agent policy: a {@code set} (a cell's column widget's handlers too),
 * 			{@code select}, {@code remove}, {@code zoomIn} or {@code add} whose widget's handlers run one (the handlers a
 * 			{@code zoomOut} runs are counted at the {@code zoomIn} or {@code add} that opened its frame), and any of
 * 			these, or a {@code zoomOut}, at a place whose record is not known (an {@code onFailure}). The derived
 * 			effect does not count an {@code allow} action reached this way, though it can change and save what it
 * 			likes, so a surfaced task's {@code readOnlyHint} reads this. Meaningful only when {@code scanned} is
 * 			{@code true}: for a task that is not scanned, {@code false} means unknown, not none
 */
public record TaskScan(@Nonnull TaskEffect effect,
						@Nonnull List<String> confirms,
						@Nonnull List<TaskHold> holds,
						boolean scanned,
						boolean handlerActions) {
	/**
	 * Creates the scan of a task whose steps were scanned and run no view handler's server action.
	 *
	 * @param effect the effect the steps derive; never {@code null}
	 * @param confirms the view confirm texts the steps can meet; never {@code null}
	 * @param holds what the steps can reach that a person must confirm; never {@code null}
	 */
	public TaskScan(@Nonnull TaskEffect effect, @Nonnull List<String> confirms, @Nonnull List<TaskHold> holds) {
		this(effect, confirms, holds, true, false);
	}
}
