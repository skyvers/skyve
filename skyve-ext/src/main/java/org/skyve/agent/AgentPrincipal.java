package org.skyve.agent;

import java.util.Set;

import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * Who is acting through the agent service: an agent, acting for a user with that user's permissions or fewer.
 *
 * <p>Invariant: {@code key} is stable for an agent across requests (one key per token for a token's agent), so that
 * what is kept for the agent between requests can be found again by it; it is never the token itself.
 *
 * <p>Threading: the record is immutable, but its user is not thread-safe: a principal belongs to one request's thread.
 *
 * @param user the user the agent acts for, whose permissions and data scope every tool applies; never {@code null}
 * @param key the agent's stable key, such as {@code token:<bizId>}; never {@code null}
 * @param actedBy the agent as the audit records it, such as {@code agent token Claude Desktop (3f9c1a2b)}; never
 * 			{@code null}
 * @param scopes what the agent may do; never {@code null}, and not changed after the principal is made
 */
public record AgentPrincipal(@Nonnull User user,
								@Nonnull String key,
								@Nonnull String actedBy,
								@Nonnull Set<AgentScope> scopes) {
	// nothing more
}
