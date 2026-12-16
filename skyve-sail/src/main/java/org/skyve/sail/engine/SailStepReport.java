package org.skyve.sail.engine;

import java.util.List;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the SAIL-to-task converter ({@link SailTaskConverter}) made of one step of a script: the step's place, as the
 * engine executor's results name it ({@link EngineStepResult#procedure()} and {@link EngineStepResult#number()}),
 * whether it converted to calls, carried nothing, or cannot cross, why, the sequences of the draft steps it became, and
 * notes for whoever finishes the draft (a value that becomes an input, a row found by text, an output candidate).
 *
 * <p>Threading: immutable.
 *
 * @param procedure the step's procedure: {@code Before Automation}, an interaction's name (its before steps and its
 * 			steps), the interaction's name with {@code " (after)"}, or {@code After Automation}; never {@code null}
 * @param number the step's number in its procedure, from 1
 * @param step the step's op-code, as SAIL XML names it, such as {@code dataEnter}; never {@code null}
 * @param result what the step became; never {@code null}
 * @param reason why it carried nothing or cannot cross, or {@code null} for a step that converted
 * @param sequences the sequences of the draft steps it became: its calls, or its {@code <unresolved>} placeholder;
 * 			empty for a step that carried nothing; never {@code null}
 * @param notes what whoever finishes the draft needs to know of the step; never {@code null}
 */
public record SailStepReport(@Nonnull String procedure,
								int number,
								@Nonnull String step,
								@Nonnull Result result,
								@Nullable String reason,
								@Nonnull List<Integer> sequences,
								@Nonnull List<String> notes) {
	/**
	 * What a step became.
	 */
	public enum Result {
		/** The step converted to the calls the engine executor makes for it. */
		CONVERTED("converted"),
		/** The step was dropped on purpose: it means nothing to a task, or only tells the converter where it is. */
		CARRIED_NOTHING("carried nothing"),
		/** The step cannot become a statement: the draft holds an {@code <unresolved>} placeholder for it. */
		CANNOT_CROSS("cannot cross");

		/** The words the plain text report uses. */
		private final String words;

		/**
		 * Makes a result.
		 *
		 * @param words the words the plain text report uses; never {@code null}
		 */
		Result(@Nonnull String words) {
			this.words = words;
		}

		/**
		 * Returns the words the plain text report uses.
		 *
		 * @return the words, such as {@code cannot cross}; never {@code null}
		 */
		public @Nonnull String words() {
			return words;
		}
	}

	/**
	 * Makes a report line, copying the lists.
	 *
	 * @param procedure the step's procedure; never {@code null}
	 * @param number the step's number in its procedure, from 1
	 * @param step the step's op-code; never {@code null}
	 * @param result what the step became; never {@code null}
	 * @param reason why it carried nothing or cannot cross, or {@code null} for a step that converted
	 * @param sequences the sequences of the draft steps it became; never {@code null}
	 * @param notes the notes; never {@code null}
	 */
	public SailStepReport {
		sequences = List.copyOf(sequences);
		notes = List.copyOf(notes);
	}

	/**
	 * Returns the line as plain text: its place, its step, what it became and why, its draft steps and its notes, such
	 * as {@code Dates #3 dataEnter: converted [4, 5]; {run} makes the value unique to a run: an input}.
	 *
	 * @return the text; never {@code null}
	 */
	public @Nonnull String text() {
		StringBuilder text = new StringBuilder(128);
		text.append(procedure).append(" #").append(number).append(' ').append(step).append(": ").append(result.words());
		if (reason != null) {
			text.append(" (").append(reason).append(')');
		}
		if (! sequences.isEmpty()) {
			text.append(' ').append(sequences);
		}
		for (String note : notes) {
			text.append("; ").append(note);
		}
		return text.toString();
	}
}
