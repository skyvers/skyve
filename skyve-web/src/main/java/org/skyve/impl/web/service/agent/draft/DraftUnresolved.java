package org.skyve.impl.web.service.agent.draft;

import jakarta.annotation.Nonnull;

/**
 * A step that could not become a statement: given to the builder by a source (the SAIL converter, for a step that
 * cannot cross), or found by the builder itself; written in the draft as {@code <unresolved step reason/>} at its
 * place, and listed in {@link TaskDraft#unresolved()}.
 *
 * <p>Threading: the record is immutable.
 *
 * @param sequence the step's place in its session or script, from 1
 * @param step the step: a SAIL step's name or an agent call's tool; never {@code null}
 * @param reason why it could not become a statement, for the agent and the person to read; never {@code null}
 */
public record DraftUnresolved(int sequence, @Nonnull String step, @Nonnull String reason) implements DraftStep {
}
