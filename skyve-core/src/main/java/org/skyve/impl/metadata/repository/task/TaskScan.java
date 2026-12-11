package org.skyve.impl.metadata.repository.task;

import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * What a task's steps can reach, as the task validator's scan finds it: the derived effect, the view confirm texts the
 * steps can meet, and the holds a person must confirm. {@code describeTask} answers it, and 3b's run confirmation shows
 * it to the person.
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
 */
public record TaskScan(@Nonnull TaskEffect effect,
						@Nonnull List<String> confirms,
						@Nonnull List<TaskHold> holds,
						boolean scanned) {
	/**
	 * Creates the scan of a task whose steps were scanned.
	 *
	 * @param effect the effect the steps derive; never {@code null}
	 * @param confirms the view confirm texts the steps can meet; never {@code null}
	 * @param holds what the steps can reach that a person must confirm; never {@code null}
	 */
	public TaskScan(@Nonnull TaskEffect effect, @Nonnull List<String> confirms, @Nonnull List<TaskHold> holds) {
		this(effect, confirms, holds, true);
	}
}
