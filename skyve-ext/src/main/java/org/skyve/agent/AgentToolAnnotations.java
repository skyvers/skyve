package org.skyve.agent;

import jakarta.annotation.Nullable;

/**
 * The MCP annotations of a tool: hints a client reads to decide, for example, whether to ask its user before a call.
 * They are hints, never enforcement: the agent service's own checks decide what a call may do.
 *
 * <p>Each hint is {@code null} when the tool does not state it, so that a transport writes only the hints that are
 * stated and a client applies the protocol's default to the rest.
 *
 * <p>Threading: the record is immutable.
 *
 * @param readOnlyHint whether the tool changes nothing, or {@code null} if not stated
 * @param destructiveHint whether a call may destroy or overwrite data, or {@code null} if not stated
 * @param idempotentHint whether a repeated call with the same arguments has no further effect, or {@code null} if not
 * 			stated
 * @param openWorldHint whether the tool reaches beyond this application, or {@code null} if not stated
 */
public record AgentToolAnnotations(@Nullable Boolean readOnlyHint,
									@Nullable Boolean destructiveHint,
									@Nullable Boolean idempotentHint,
									@Nullable Boolean openWorldHint) {
}
