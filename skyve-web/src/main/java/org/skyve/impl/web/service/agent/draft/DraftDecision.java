package org.skyve.impl.web.service.agent.draft;

import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * A decision a draft leaves to the agent and the person: what the builder could not know from the steps alone (whether
 * a value is an input or a constant, which columns find a row, what a task should be called), with the steps it rests
 * on.
 *
 * <p>Threading: the record is immutable once made; the builder does not change {@code calls} after.
 *
 * @param code what kind of decision it is, a short camelCase code the builder defines; never {@code null}
 * @param message the decision, for the agent and the person to read; never {@code null}
 * @param calls the sequence numbers of the steps it rests on; never {@code null}
 */
public record DraftDecision(@Nonnull String code, @Nonnull String message, @Nonnull List<Integer> calls) {
}
