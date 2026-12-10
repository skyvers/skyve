package org.skyve.agent;

import java.util.ArrayList;
import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * A question application code asked during a call ({@code Dialogs.ask} or {@code Dialogs.confirm}), which waits for its
 * answer: the answer of {@link AgentService#call(AgentPrincipal, String, java.util.Map)} refused
 * {@value AgentAnswer#QUESTION_PENDING} by the call that asked it.
 *
 * <p>A transport that can ask the person (MCP form elicitation) shows the message, titled with the record, with a
 * choice of the buttons that go on ({@link #goingOn()}), and calls
 * {@link AgentService#answer(AgentPrincipal, String, String, String, java.util.Map)} with the id and the person's
 * choice, or with none for a decline. An agent answers with the {@code answer} tool, by the id the observation shows
 * it.
 *
 * <p>Threading: the record is immutable.
 *
 * @param id the pending question's id: opaque, single use, short-lived and bound to the principal and the
 * 			conversation; never {@code null}
 * @param title a short plain-text title of the record the call was on when it asked; never {@code null}
 * @param message the question's title and message, in plain text; never {@code null}
 * @param buttons the codes of the question's buttons ({@code org.skyve.dialog.Question.Button} names), in order;
 * 			never {@code null} or empty
 * @param aborts the codes of those buttons that end the call with nothing run; never {@code null}
 */
public record AgentQuestion(@Nonnull String id,
							@Nonnull String title,
							@Nonnull String message,
							@Nonnull List<String> buttons,
							@Nonnull List<String> aborts) {
	/**
	 * Copies the lists, so that the record cannot be changed through them.
	 *
	 * @param id the pending question's id; never {@code null}
	 * @param title the record's title; never {@code null}
	 * @param message the question; never {@code null}
	 * @param buttons the buttons' codes; never {@code null}
	 * @param aborts the codes of the buttons that end the call; never {@code null}
	 */
	public AgentQuestion {
		buttons = List.copyOf(buttons);
		aborts = List.copyOf(aborts);
	}

	/**
	 * Returns the codes of the buttons that do not end the call: those a person's form offers.
	 *
	 * @return the codes, in order; never {@code null}
	 */
	public @Nonnull List<String> goingOn() {
		List<String> result = new ArrayList<>(buttons);
		result.removeAll(aborts);
		return result;
	}

	/**
	 * Returns the question as text without its id, so that logging or printing it never shows the id.
	 *
	 * @return the title, message and buttons; never {@code null}
	 */
	@Override
	public @Nonnull String toString() {
		return "AgentQuestion[title=" + title + ", message=" + message + ", buttons=" + buttons + ", aborts=" + aborts + ']';
	}
}
