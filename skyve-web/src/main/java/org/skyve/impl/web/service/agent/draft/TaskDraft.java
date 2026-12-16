package org.skyve.impl.web.service.agent.draft;

import java.util.List;

import org.skyve.impl.metadata.repository.task.TaskMetaData;

import jakarta.annotation.Nonnull;

/**
 * A task draft: the task, as a model and as the XML of a task file, the decisions left to the agent and the person,
 * and the steps it could not carry (each also an {@code <unresolved>} element in the task, which the validator
 * refuses, so a draft that still holds one cannot be saved or run).
 *
 * <p>Threading: the record is immutable once made; the builder does not change its parts after.
 *
 * @param task the drafted task; never {@code null}
 * @param xml the task as the XML of a task file; never {@code null}
 * @param decisions the decisions left to the agent and the person, in the order of the steps they rest on; never
 * 			{@code null}
 * @param unresolved the steps it could not carry, in order; never {@code null}
 */
public record TaskDraft(@Nonnull TaskMetaData task,
						@Nonnull String xml,
						@Nonnull List<DraftDecision> decisions,
						@Nonnull List<DraftUnresolved> unresolved) {
}
