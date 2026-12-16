package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The session log (P19, decision 126): every call through {@code DefaultAgentService.gate}, kept in node memory per
 * principal key, bounded and expiring with the agent conversations, never persisted or logged, and read only by the
 * key that made it, so that {@value AgentToolNames#DRAFT_TASK} can draft a task from what an agent did.
 *
 * <p>Seam (3c): S7 keeps the calls; until then nothing is kept.
 *
 * <p>Threading: thread-safe; calls of one principal key can arrive on several request threads.
 */
final class AgentSessionLog {
	/**
	 * Prevents instances.
	 */
	private AgentSessionLog() {
	}

	/**
	 * Keeps one call of the gate in its principal key's log: called by {@code DefaultAgentService.gate} after the call
	 * has answered, for every tool, refused calls and a task run's own calls included.
	 *
	 * <p>It never throws: it runs after the call has answered (and may have committed), outside the gate's {@code try},
	 * so an exception here would replace the call's answer. Any call the gate can be given must be recordable.
	 *
	 * @param principal the agent that called; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments, as the agent sent them; never {@code null}
	 * @param reply the person's confirmation or answer the call carried, or {@code null} for a plain call
	 * @param answer the call's answer or refusal; {@code null} only if the gate made none, which it does not, as it
	 * 			answers every {@link RuntimeException} as a refusal
	 */
	static void record(@Nonnull AgentPrincipal principal,
						@Nonnull String tool,
						@Nonnull Map<String, Object> arguments,
						@Nullable DefaultAgentService.Reply reply,
						@Nullable AgentAnswer answer) {
		// seam: S7 keeps the call
	}
}
