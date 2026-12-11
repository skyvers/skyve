package org.skyve.impl.metadata.repository.task;

import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * What a task's steps can reach, as the task validator's scan finds it: the derived effect, the view confirm texts the
 * steps can meet, and the holds a person must confirm. {@code describeTask} answers it, and 3b's run confirmation shows
 * it to the person.
 *
 * <p>Threading: immutable when its lists are (the scan makes them unmodifiable).
 *
 * @param effect the effect the steps derive, which the declared effect must be at least; never {@code null}
 * @param confirms the view confirm texts the steps can meet, in the order first met; never {@code null}
 * @param holds what the steps can reach that a person must confirm, in the order first met; never {@code null}
 */
public record TaskScan(@Nonnull TaskEffect effect, @Nonnull List<String> confirms, @Nonnull List<TaskHold> holds) {
	// a value
}
