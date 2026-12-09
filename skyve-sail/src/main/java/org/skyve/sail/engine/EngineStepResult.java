package org.skyve.sail.engine;

import java.util.List;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What one SAIL step did when {@link SailEngineExecutor} ran it through the agent engine.
 *
 * <p>Threading: the record is immutable.
 *
 * @param procedure the interaction (or {@code Before Automation}, {@code After Automation}) the step is in; never
 * 			{@code null}
 * @param number the step's number in its procedure, from 1
 * @param opCode the step's element name in SAIL XML, such as {@code dataGridNew}; never {@code null}
 * @param step the step much as it appears in SAIL XML, with its attributes (a password masked); never {@code null}
 * @param outcome what happened; never {@code null}
 * @param reason why the step failed or was not run, or {@code null} when it passed
 */
public record EngineStepResult(@Nonnull String procedure,
								int number,
								@Nonnull String opCode,
								@Nonnull String step,
								@Nonnull Outcome outcome,
								@Nullable String reason) {
	/**
	 * What happened to a step.
	 */
	public enum Outcome {
		/** The step ran and every check it makes held. */
		PASSED,
		/** The step threw, or a check it makes failed. */
		FAILED,
		/** The executor has no mapping for the step yet: it failed with "not yet supported". */
		NOT_SUPPORTED,
		/** An earlier step of the procedure threw, so the step did not run. */
		NOT_RUN
	}

	/**
	 * Lays results out as a table a person can read, one step a line: the outcome, the procedure and step number, the
	 * step, and the reason.
	 *
	 * <p>Complexity: O(n) in the total length of the results.
	 *
	 * @param results the results, in the order the steps ran; never {@code null}
	 * @return the table, with a count of each outcome first; never {@code null}
	 */
	public static @Nonnull String table(@Nonnull List<EngineStepResult> results) {
		int[] counts = new int[Outcome.values().length];
		for (EngineStepResult result : results) {
			counts[result.outcome().ordinal()]++;
		}
		StringBuilder table = new StringBuilder(128 + results.size() * 96);
		table.append(results.size()).append(" steps:");
		for (Outcome outcome : Outcome.values()) {
			table.append(' ').append(outcome).append(' ').append(counts[outcome.ordinal()]);
		}
		for (EngineStepResult result : results) {
			table.append('\n').append(String.format("%-13s", result.outcome())).append(' ');
			table.append(result.procedure()).append(" #").append(result.number()).append(' ').append(result.step());
			String reason = result.reason();
			if (reason != null) {
				table.append(" -- ").append(reason);
			}
		}
		return table.toString();
	}
}
