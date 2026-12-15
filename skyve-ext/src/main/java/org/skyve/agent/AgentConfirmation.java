package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nonnull;

/**
 * A change that the person the agent acts for must confirm before it runs, such as a delete or an action tagged
 * {@code human}: the answer of
 * {@link AgentService#call(AgentPrincipal, String, java.util.Map)} refused {@code humanConfirmationRequired}.
 *
 * <p>A transport that can ask the person (MCP form elicitation) shows the message and title, and on the person's
 * acceptance calls {@link AgentService#confirm(AgentPrincipal, String, String, java.util.Map)} with the id. A transport
 * that cannot ask the person never shows the id to the agent: the agent could otherwise confirm the change by itself.
 *
 * <p>The operations say what the confirmation lets run, by key, so that an in-process caller (the task runner) can tell
 * whether a hold is within what a person already confirmed for a run without reading the message: an action tagged
 * {@code human} by {@code <module>.<document>.<action class>} with how many times the held call runs it, or a delete
 * by the implicit action's name {@code Delete} once. A delete is bound to its record (decision 69), which the
 * operations do not name, so a hold that holds {@code Delete} is never within a task run's confirmation: the runner
 * always passes it to the person. A confirmation the agent service makes in-process always names at least one
 * operation, so empty operations mean unknown. A transport does not show them.
 *
 * <p>Threading: the record is immutable.
 *
 * @param id the pending confirmation's id: opaque, single use, short-lived and bound to the principal and the
 * 			conversation; never {@code null}
 * @param message what the person is asked, in plain text; never {@code null}
 * @param title a short plain-text title of what is confirmed: the record the operation is on; never {@code null}
 * @param operations what the confirmation lets run, by key, each with its count; never {@code null}, and empty when
 * 			unknown (a transport's confirmation read from the wire), which an in-process caller takes as nothing confirmed
 */
public record AgentConfirmation(@Nonnull String id,
								@Nonnull String message,
								@Nonnull String title,
								@Nonnull Map<String, Integer> operations) {
	/**
	 * Copies the operations, so that the record cannot be changed through them.
	 *
	 * @param id the pending confirmation's id; never {@code null}
	 * @param message what the person is asked; never {@code null}
	 * @param title what is confirmed; never {@code null}
	 * @param operations what the confirmation lets run, by key; never {@code null}
	 */
	public AgentConfirmation {
		operations = Map.copyOf(operations);
	}

	/**
	 * Creates a confirmation whose operations are unknown: one a transport read from the wire, which carries none.
	 *
	 * @param id the pending confirmation's id; never {@code null}
	 * @param message what the person is asked; never {@code null}
	 * @param title what is confirmed; never {@code null}
	 */
	public AgentConfirmation(@Nonnull String id, @Nonnull String message, @Nonnull String title) {
		this(id, message, title, Map.of());
	}

	/**
	 * Returns the confirmation as text without its id, so that logging or printing it never shows the id.
	 *
	 * @return the message, title and operations; never {@code null}
	 */
	@Override
	public @Nonnull String toString() {
		return "AgentConfirmation[message=" + message + ", title=" + title + ", operations=" + operations + ']';
	}
}
