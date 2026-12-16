package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.agent.AgentPrincipal;

import jakarta.annotation.Nonnull;

/**
 * The {@value AgentToolNames#DRAFT_TASK} tool: a task drafted from the principal's own session log
 * ({@link AgentSessionLog}) by the draft builder ({@code org.skyve.impl.web.service.agent.draft.TaskDraftBuilder}).
 *
 * <p>Seam (3c): S7 builds it; until then it is refused {@value AgentRefusal#UNSUPPORTED}.
 *
 * <p>Threading: stateless.
 */
final class AgentDrafts {
	/**
	 * Prevents instances.
	 */
	private AgentDrafts() {
	}

	/**
	 * Drafts a task from the principal's session log.
	 *
	 * @param principal the agent; never {@code null}
	 * @param arguments the call's arguments: {@code c}, optional; never {@code null}
	 * @return the result, as {@value AgentToolNames#DRAFT_TASK}'s output schema gives it; never {@code null}
	 * @throws AgentRefusal for a call the tool refuses
	 */
	static @Nonnull Map<String, Object> draftTask(@Nonnull AgentPrincipal principal, @Nonnull Map<String, Object> arguments) {
		throw new AgentRefusal(AgentRefusal.UNSUPPORTED, "draftTask is not built yet");
	}
}
