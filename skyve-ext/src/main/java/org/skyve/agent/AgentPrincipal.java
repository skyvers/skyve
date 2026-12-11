package org.skyve.agent;

import java.util.Set;

import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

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
 * @param scopes what the agent may do; never {@code null}; the principal keeps an unmodifiable copy
 * @param taskRun the agent task run the agent acts in, which every audit row the call writes records, or {@code null}
 * 			for a call no task run makes; the runner sets it on a copy of the caller's principal
 * 			({@link #withTaskRun(String)}) for every call of a run
 */
public record AgentPrincipal(@Nonnull User user,
								@Nonnull String key,
								@Nonnull String actedBy,
								@Nonnull Set<AgentScope> scopes,
								@Nullable String taskRun) {
	/**
	 * Creates a principal, copying its scopes, so that they cannot change after it is made.
	 *
	 * @param user the user the agent acts for; never {@code null}
	 * @param key the agent's stable key; never {@code null}
	 * @param actedBy the agent as the audit records it; never {@code null}
	 * @param scopes what the agent may do; never {@code null}, and holding no {@code null}
	 * @param taskRun the agent task run the agent acts in, or {@code null} for none
	 * @throws NullPointerException if the scopes are or hold {@code null}
	 */
	public AgentPrincipal {
		scopes = Set.copyOf(scopes);
	}

	/**
	 * Creates a principal that acts in no agent task run.
	 *
	 * @param user the user the agent acts for; never {@code null}
	 * @param key the agent's stable key; never {@code null}
	 * @param actedBy the agent as the audit records it; never {@code null}
	 * @param scopes what the agent may do; never {@code null}, and holding no {@code null}
	 * @throws NullPointerException if the scopes are or hold {@code null}
	 */
	public AgentPrincipal(@Nonnull User user,
							@Nonnull String key,
							@Nonnull String actedBy,
							@Nonnull Set<AgentScope> scopes) {
		this(user, key, actedBy, scopes, null);
	}

	/**
	 * Returns a copy of this principal that acts in an agent task run: the same user, key, agent and scopes.
	 *
	 * @param run the task run, or {@code null} for a copy that acts in none
	 * @return the copy; never {@code null}
	 */
	public @Nonnull AgentPrincipal withTaskRun(@Nullable String run) {
		return new AgentPrincipal(user, key, actedBy, scopes, run);
	}
}
