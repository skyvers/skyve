package org.skyve.sail.engine;

import java.util.List;

import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraft;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * One part of a SAIL script as the SAIL-to-task converter ({@link SailTaskConverter}) made it: an interaction (its
 * before steps, its steps and its after steps), or the automation's before or after steps. Its draft steps are the
 * calls the engine executor makes for each step that converts, and an {@code <unresolved>} placeholder for each step
 * that cannot cross, numbered from 1 in the part's order; its task draft is what the task draft builder
 * ({@code TaskDraftBuilder}) makes of them; its report has a line for every step of the part, in order.
 *
 * <p>Threading: immutable.
 *
 * @param name the part's name: the interaction's name, or {@code Before Automation} or {@code After Automation};
 * 			never {@code null}
 * @param steps the draft steps, in order, each sequence one more than the one before it, from 1; never {@code null}
 * @param report a line for each step of the part, in the order of the script; never {@code null}
 * @param draft the task draft of the steps: its XML, its decisions and the steps it could not carry (each step that
 * 			cannot cross among them, and any call the builder has no statement for); {@code null} when no call of the
 * 			part names a module (a part that only carries nothing or cannot cross), since a task is of a module
 */
public record SailConversion(@Nonnull String name,
								@Nonnull List<DraftStep> steps,
								@Nonnull List<SailStepReport> report,
								@Nullable TaskDraft draft) {
	/**
	 * Makes a part, copying the lists.
	 *
	 * @param name the part's name; never {@code null}
	 * @param steps the draft steps; never {@code null}
	 * @param report the report's lines; never {@code null}
	 * @param draft the task draft, or {@code null}
	 */
	public SailConversion {
		steps = List.copyOf(steps);
		report = List.copyOf(report);
	}

	/**
	 * Returns the report as plain text: the part's name, then a line for each step.
	 *
	 * @return the text, its lines separated by new lines; never {@code null}
	 */
	public @Nonnull String text() {
		StringBuilder result = new StringBuilder(64 * (report.size() + 1));
		result.append(name).append('\n');
		for (SailStepReport line : report) {
			result.append("  ").append(line.text()).append('\n');
		}
		return result.toString();
	}
}
