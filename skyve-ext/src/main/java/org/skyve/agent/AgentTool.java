package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A tool of the agent service, as a transport lists it to an agent.
 *
 * <p>Threading: the record is immutable, and its schemas are not changed after it is made.
 *
 * @param name the name a call gives, such as {@code query}; never {@code null}
 * @param title a short human-readable title; never {@code null}
 * @param description what the tool does, for an agent to read; never {@code null}
 * @param inputSchema the JSON Schema (2020-12) of the tool's arguments, as maps, lists and scalars that
 * 			{@link org.skyve.util.JSON#marshall(Object)} writes; never {@code null}
 * @param outputSchema the JSON Schema (2020-12) of the tool's result; never {@code null}
 * @param scope the scope a principal needs to see and call the tool; never {@code null}
 * @param annotations the tool's MCP annotations, or {@code null} for none
 */
public record AgentTool(@Nonnull String name,
						@Nonnull String title,
						@Nonnull String description,
						@Nonnull Map<String, Object> inputSchema,
						@Nonnull Map<String, Object> outputSchema,
						@Nonnull AgentScope scope,
						@Nullable AgentToolAnnotations annotations) {
	/**
	 * Makes a tool with no annotations.
	 *
	 * @param name the name a call gives; never {@code null}
	 * @param title a short human-readable title; never {@code null}
	 * @param description what the tool does, for an agent to read; never {@code null}
	 * @param inputSchema the JSON Schema of the tool's arguments; never {@code null}
	 * @param outputSchema the JSON Schema of the tool's result; never {@code null}
	 * @param scope the scope a principal needs to see and call the tool; never {@code null}
	 */
	public AgentTool(@Nonnull String name,
						@Nonnull String title,
						@Nonnull String description,
						@Nonnull Map<String, Object> inputSchema,
						@Nonnull Map<String, Object> outputSchema,
						@Nonnull AgentScope scope) {
		this(name, title, description, inputSchema, outputSchema, scope, null);
	}
}
