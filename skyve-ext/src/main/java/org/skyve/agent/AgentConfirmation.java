package org.skyve.agent;

import jakarta.annotation.Nonnull;

/**
 * A change that the person the agent acts for must confirm before it runs, such as a delete or an action tagged
 * {@code @AgentPolicy(human)}: the answer of
 * {@link AgentService#call(AgentPrincipal, String, java.util.Map)} refused {@code humanConfirmationRequired}.
 *
 * <p>A transport that can ask the person (MCP form elicitation) shows the message and title, and on the person's
 * acceptance calls {@link AgentService#confirm(AgentPrincipal, String, String, java.util.Map)} with the id. A transport
 * that cannot ask the person never shows the id to the agent: the agent could otherwise confirm the change by itself.
 *
 * <p>Threading: the record is immutable.
 *
 * @param id the pending confirmation's id: opaque, single use, short-lived and bound to the principal and the
 * 			conversation; never {@code null}
 * @param message what the person is asked, in plain text; never {@code null}
 * @param title a short plain-text title of what is confirmed: the record the operation is on; never {@code null}
 */
public record AgentConfirmation(@Nonnull String id, @Nonnull String message, @Nonnull String title) {
	/**
	 * Returns the confirmation as text without its id, so that logging or printing it never shows the id.
	 *
	 * @return the message and title; never {@code null}
	 */
	@Override
	public @Nonnull String toString() {
		return "AgentConfirmation[message=" + message + ", title=" + title + ']';
	}
}
