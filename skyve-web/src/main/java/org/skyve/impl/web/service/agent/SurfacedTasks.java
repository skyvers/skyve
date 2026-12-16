package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentTool;

import jakarta.annotation.Nonnull;

/**
 * File tasks surfaced as tools of their own (P7 (c), decision 114): a task with {@code surface="tool"} is listed as
 * {@code <module>_<Name>}, with its contract's typed schemas, to a principal who may run it, and a call of it runs the
 * task in one call through the task runner.
 *
 * <p>Seam (3c): S9 builds it; until then no tool is a surfaced task.
 *
 * <p>Threading: stateless.
 */
final class SurfacedTasks {
	/**
	 * Prevents instances.
	 */
	private SurfacedTasks() {
	}

	/**
	 * Indicates whether a tool, as {@code AgentTools.tool(principal, name)} found it, is a surfaced task.
	 *
	 * @param tool the tool; never {@code null}
	 * @return {@code true} if a call of it runs a task
	 */
	static boolean isSurfaced(@Nonnull AgentTool tool) {
		return false;
	}

	/**
	 * Runs a surfaced task's tool: its arguments are the task's inputs.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the surfaced task's tool; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @return the run's answer, as {@value AgentToolNames#RUN_TASK} answers; never {@code null}
	 */
	static @Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal, @Nonnull AgentTool tool, @Nonnull Map<String, Object> arguments) {
		throw new AgentRefusal(AgentRefusal.UNSUPPORTED, "Surfaced tasks are not built yet");
	}
}
