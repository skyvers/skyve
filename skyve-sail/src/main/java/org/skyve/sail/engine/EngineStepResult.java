package org.skyve.sail.engine;

import java.util.List;
import java.util.Locale;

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
 * @param reason why the step failed, was not run or is vacuous, or {@code null} when it passed
 * @param holds each confirmation the step met and how the script answered it, in the order met (empty if none); a
 * 			lost or extra hold shows when two runs are compared; never {@code null}
 */
public record EngineStepResult(@Nonnull String procedure,
								int number,
								@Nonnull String opCode,
								@Nonnull String step,
								@Nonnull Outcome outcome,
								@Nullable String reason,
								@Nonnull List<Hold> holds) {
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
		/**
		 * An earlier step of the procedure threw, so the step did not run; or the step skipped the test (its reason says
		 * so), as a browser skips it, and no later step runs.
		 */
		NOT_RUN,
		/**
		 * A check that held, but after a step that did nothing (not supported), with no navigation, login or logout
		 * since, so it may hold only because that step did nothing: not a pass, and not parity. Its reason names that
		 * step, and its procedure when it is another.
		 */
		VACUOUS
	}

	/**
	 * What a confirmation is for.
	 */
	public enum HoldKind {
		/** The engine holds a delete for the person. */
		DELETE("delete"),
		/** The engine holds an action tagged {@code @AgentPolicy(human)} (or a call that reaches one) for the person. */
		HUMAN_ACTION("human action"),
		/** The view's action asks for confirmation, as a browser's dialog does. */
		VIEW_CONFIRMATION("view confirmation"),
		/** Application code asks a server-side question ({@code Dialogs.ask}), which the step answers. */
		QUESTION("question");

		/** What the table calls the kind. */
		private final String label;

		/**
		 * Creates a kind.
		 *
		 * @param label what the table calls it; never {@code null}
		 */
		HoldKind(String label) {
			this.label = label;
		}
	}

	/**
	 * How the script answered a confirmation.
	 */
	public enum HoldAnswer {
		/** The step confirmed it, as a person clicking OK (or Yes, for a question). */
		CONFIRMED,
		/**
		 * The step declined it ({@code confirm="false"}), and what it asked for did not run; or, for a question whose
		 * No goes on, answered No.
		 */
		DECLINED
	}

	/**
	 * A confirmation a step met: what was held and how the script answered. It never holds the id of the engine's
	 * pending confirmation, which is single use and lets a call run.
	 *
	 * <p>Threading: the record is immutable.
	 *
	 * @param kind what the confirmation is for; never {@code null}
	 * @param tool the tool the step called, whose call was held or whose action asks; never {@code null}
	 * @param subject the record the engine's hold is on (its title), or the view's action that asks; never {@code null}
	 * @param message what the person is asked, as plain text, which names the action or delete; never {@code null}
	 * @param answer how the script answered it; never {@code null}
	 */
	public record Hold(@Nonnull HoldKind kind,
						@Nonnull String tool,
						@Nonnull String subject,
						@Nonnull String message,
						@Nonnull HoldAnswer answer) {
		/**
		 * Describes the hold on one line, as the table shows it.
		 *
		 * @return the description; never {@code null}
		 */
		public @Nonnull String describe() {
			return kind.label + " held by " + tool + " on " + subject + " (" + message + "): " + answer.name().toLowerCase(Locale.ROOT);
		}
	}

	/**
	 * Lays results out as a table a person can read, one step a line: the outcome, the procedure and step number, the
	 * step, and the reason, then a line for each confirmation it met.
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
			for (Hold hold : result.holds()) {
				table.append("\n              hold: ").append(hold.describe());
			}
		}
		return table.toString();
	}
}
