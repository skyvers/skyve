package org.skyve.agent;

import java.util.ArrayList;
import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * A question that waits for its answer: one application code asked during a call ({@code Dialogs.ask} or
 * {@code Dialogs.confirm}), the answer of {@link AgentService#call(AgentPrincipal, String, java.util.Map)} refused
 * {@value AgentAnswer#QUESTION_PENDING} by the call that asked it; or one an agent task run asks (an {@code <ask>}
 * statement, or a {@code <find>} that found several records), refused so by the run.
 *
 * <p>A transport that can ask the person (MCP form elicitation) shows the message, titled with the record, with a
 * choice among the options that go on ({@link #goingOnOptions()}), each shown by its label, and calls
 * {@link AgentService#answer(AgentPrincipal, String, String, String, java.util.Map)} with the id and the code of the
 * person's choice, or with none for a decline. An agent answers with the {@code answer} tool, by the id the observation
 * or the run shows it.
 *
 * <p>Threading: the record is immutable.
 *
 * @param id the pending question's id: opaque, single use, short-lived and bound to the principal and the
 * 			conversation or run; never {@code null}
 * @param title a short plain-text title of the record the call was on when it asked, or of the run; never {@code null}
 * @param message the question's title and message, in plain text; never {@code null}
 * @param options the question's choices, in order: for application code's question, its buttons
 * 			({@code org.skyve.dialog.Question.Button} names as codes); for a run's, the {@code <ask>}'s options or the
 * 			candidates' bizIds with their descriptions as labels; never {@code null} or empty
 * @param aborts the codes of those options that end the call with nothing run; never {@code null}
 */
public record AgentQuestion(@Nonnull String id,
							@Nonnull String title,
							@Nonnull String message,
							@Nonnull List<Option> options,
							@Nonnull List<String> aborts) {
	/**
	 * One choice of a question: the code an answer gives, and what a person is shown.
	 *
	 * <p>Threading: the record is immutable.
	 *
	 * @param code the code the answer gives back; never {@code null}
	 * @param label the choice as a person reads it, in plain text; never {@code null}
	 */
	public record Option(@Nonnull String code, @Nonnull String label) {
		// a value
	}

	/**
	 * Copies the lists, so that the record cannot be changed through them.
	 *
	 * @param id the pending question's id; never {@code null}
	 * @param title the record's title; never {@code null}
	 * @param message the question; never {@code null}
	 * @param options the choices; never {@code null}
	 * @param aborts the codes of the choices that end the call; never {@code null}
	 */
	public AgentQuestion {
		options = List.copyOf(options);
		aborts = List.copyOf(aborts);
	}

	/**
	 * Makes a question whose choices are buttons, each labelled with its own code: application code's question, whose
	 * buttons a transport shows by their codes.
	 *
	 * @param id the pending question's id; never {@code null}
	 * @param title the record's title; never {@code null}
	 * @param message the question; never {@code null}
	 * @param buttons the buttons' codes, in order; never {@code null}
	 * @param aborts the codes of the buttons that end the call; never {@code null}
	 * @return the question; never {@code null}
	 */
	public static @Nonnull AgentQuestion ofButtons(@Nonnull String id,
													@Nonnull String title,
													@Nonnull String message,
													@Nonnull List<String> buttons,
													@Nonnull List<String> aborts) {
		List<Option> options = new ArrayList<>(buttons.size());
		for (String button : buttons) {
			options.add(new Option(button, button));
		}
		return new AgentQuestion(id, title, message, options, aborts);
	}

	/**
	 * Returns the codes of the question's choices, in order.
	 *
	 * @return a new list of the codes; never {@code null}
	 */
	public @Nonnull List<String> buttons() {
		List<String> result = new ArrayList<>(options.size());
		for (Option option : options) {
			result.add(option.code());
		}
		return result;
	}

	/**
	 * Returns the codes of the choices that do not end the call: those a person's form offers.
	 *
	 * @return the codes, in order; never {@code null}
	 */
	public @Nonnull List<String> goingOn() {
		List<String> result = buttons();
		result.removeAll(aborts);
		return result;
	}

	/**
	 * Returns the choices that do not end the call, with their labels: those a person's form offers.
	 *
	 * @return the choices, in order; never {@code null}
	 */
	public @Nonnull List<Option> goingOnOptions() {
		List<Option> result = new ArrayList<>(options.size());
		for (Option option : options) {
			if (! aborts.contains(option.code())) {
				result.add(option);
			}
		}
		return result;
	}

	/**
	 * Returns the question as text without its id, so that logging or printing it never shows the id.
	 *
	 * @return the title, message and choices; never {@code null}
	 */
	@Override
	public @Nonnull String toString() {
		return "AgentQuestion[title=" + title + ", message=" + message + ", options=" + options + ", aborts=" + aborts + ']';
	}
}
