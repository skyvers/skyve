package org.skyve.agent;

import java.util.List;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent service: one protocol-neutral entry point through which agents find out what a user can see and read it,
 * with that user's permissions or fewer. A transport (MCP over HTTP first) authenticates a request, lists the tools and
 * calls them through this interface, so that every transport and every tool goes through the same gate.
 *
 * <p>Obtained through {@link org.skyve.EXT#getAgentService()}. Nothing answers unless the user's customer lists roles
 * in {@code <agentRoles>} and the user holds one ({@link org.skyve.metadata.user.User#canUseAgents()}).
 *
 * <p>Thread-safe: Skyve's implementation keeps the rate limit's counters and the open conversations' index and locks,
 * which are safe for concurrent use.
 */
public interface AgentService {
	/**
	 * Returns the principal for a bearer token, and makes its user the thread's persistence user.
	 *
	 * <p>The token is bare: the transport strips its scheme (such as HTTP's {@code Bearer}). A token that cannot be a
	 * Skyve token is refused before the database is read. A token answers a fresh copy of its user, with the user's
	 * roles, menus and data scope, and that user records the token as who acted ({@code getActedBy()}).
	 *
	 * <p>Every request that presents a good token counts once against its principal's rate limit, whatever the
	 * request then does: a transport authenticates each request once, and {@link #call} does not count again.
	 *
	 * <p>Precondition: the thread's persistence has begun. Postcondition: once the token has been looked up, its
	 * transaction has ended (committed), so that recording the token's use, on a connection of its own, never waits on
	 * it; the caller begins another before it calls a tool. A malformed token is refused before the lookup, and then
	 * the transaction is left as it was, not ended.
	 *
	 * <p>Side effects: reads the token and its user; counts the request against the principal's rate limit; records
	 * when the token was last used, in a transaction of its own, at most every few minutes; sets the thread's
	 * persistence user; logs why a token is refused (never the token).
	 *
	 * @param token the bearer token, without its scheme; never {@code null}
	 * @return the principal, or {@code null} for a malformed, unknown, expired or revoked token, a token whose user is
	 * 			inactive or has no roles, or a token with no scope this node knows (a transport answers 401)
	 * @throws AgentRateLimitException if the token is good but its principal is over its rate limit (a transport
	 * 			answers 429 with {@code Retry-After}); the transaction has ended, and the thread's persistence user is
	 * 			not set
	 * @throws org.skyve.domain.messages.SecurityException if the token is good but its user may not use agents: the
	 * 			customer's public user, a user with no agent role, or a user who must change their password, as a
	 * 			sign-in would make them first (a transport answers 403)
	 */
	@Nullable AgentPrincipal authenticate(@Nonnull String token);

	/**
	 * Returns the tools the principal may call, in a fixed order: the fixed tools of the principal's scopes, then, for
	 * the {@code write} scope, the task files surfaced as tools of their own that the task catalogue lists to the
	 * principal's user. The list therefore changes with the user's roles and the customer's task overrides, not only
	 * with the scopes, so a transport may cache it per principal for a short while only, and still checks each call.
	 *
	 * <p>Precondition: for a principal with the {@code write} scope, the thread's persistence is begun and its user is
	 * the principal's user, as for {@link #call}: listing the surfaced tasks reads the customer's task overrides.
	 *
	 * @param principal the agent; never {@code null}
	 * @return the tools whose scope the principal has; never {@code null}
	 * @throws IllegalStateException if a surfaced task makes a tool name that is not valid (a task file past a skipped
	 * 			build check)
	 */
	@Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal);

	/**
	 * Returns the tool of a name that the principal may call, as {@link #tools} lists it, without listing the others:
	 * a transport's check that a call names one of the principal's tools. A name the principal may not see is
	 * {@code null}, exactly as a name no tool has.
	 *
	 * <p>Precondition: as {@link #tools}.
	 *
	 * <p>Complexity: this default lists the tools, O(t); Skyve's implementation looks the name up, reading the task
	 * catalogue only for a surfaced task's name.
	 *
	 * @param principal the agent; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @return the tool, or {@code null} if the principal has none of that name
	 * @throws IllegalStateException as {@link #tools}: this default lists every tool, so for any name; Skyve's
	 * 			implementation only for a surfaced task's name
	 */
	default @Nullable AgentTool tool(@Nonnull AgentPrincipal principal, @Nonnull String name) {
		for (AgentTool tool : tools(principal)) {
			if (tool.name().equals(name)) {
				return tool;
			}
		}
		return null;
	}

	/**
	 * Returns what a transport tells an agent about this service before it calls a tool: that everything runs as the
	 * token's user, where to start, how to page, and what a refusal means. MCP sends it in the {@code instructions} of
	 * {@code initialize} and {@code server/discover}.
	 *
	 * @return the instructions, as plain text for an agent to read; never {@code null}, and the same for every
	 * 			principal
	 */
	@Nonnull String instructions();

	/**
	 * Runs one tool through the gate: the principal's scope, the tool, and one log line. The request was counted
	 * against the rate limit when it was authenticated.
	 *
	 * <p>Precondition: the thread's persistence is begun and its user is the principal's user (the same instance).
	 * The caller ends that transaction; it should roll it back, so that a read changes nothing even if code it reaches
	 * tries to.
	 *
	 * <p>A {@link AgentScope#write} tool works on a conversation, which has a persistence of its own. The tool first
	 * rolls back the caller's transaction, which has nothing left to do once the principal is authenticated, so that
	 * the call holds one database connection, the conversation's, not two. It then makes the conversation's persistence
	 * the thread's, runs in its transaction, and commits and closes that transaction, keeping the conversation for the
	 * principal's next call, when the operation changed the conversation; a refused or failed operation is rolled back
	 * and the conversation stays as it was. Three exceptions: an operation refused
	 * {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED} (a delete, or a call that would run an action tagged
	 * {@code human}) keeps one write, the pending confirmation, kept with the conversation as it was
	 * before the call; a call refused {@code questionPending} because application code asked a question keeps one
	 * write too, the pending question, kept with the conversation as it was before the call (what the code did before
	 * it asked is rolled back, but work it started outside the transaction, such as {@code EXT.runAsync}, is not undone
	 * and runs again when the answer replays the call); and application code that commits and keeps the conversation itself (with
	 * {@link org.skyve.web.WebContext#cacheConversationAndCycleTransaction()}) has kept what it had done by then, even
	 * if the operation is refused later, as in a browser. Either way the caller's persistence is the thread's again when the
	 * call returns, even if closing the conversation's failed; after a write tool it has no transaction, so the
	 * caller's rollback does nothing, and the caller still rolls back and closes it as after a read tool.
	 *
	 * <p>Side effects: logs the call (never a value the caller sent or a value read). A write tool marks the request
	 * bound to the thread askable or not, and sets the answers to its questions on it, and clears both when it
	 * returns, so call it on a request of its own, never from inside a browser's request, whose own answers it would
	 * clear.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool's name; never {@code null}
	 * @param arguments the tool's arguments, as
	 * 			{@link org.skyve.util.JSON#unmarshall(String, Class) JSON.unmarshall(body, Map.class)} reads them;
	 * 			never {@code null}. Not the one-argument {@link org.skyve.util.JSON#unmarshall(String)}: it reads a
	 * 			leading {@code "class"} key as a Java type, which it loads and instantiates, and agents write the body.
	 * @return the result, or a refusal (see {@link AgentAnswer}); never {@code null}
	 * @throws IllegalStateException if the thread's persistence user is not the principal's user
	 * @throws RuntimeException any other failure of the tool, which is not a refusal; it propagates to the transport,
	 * 			which answers it as an error
	 */
	@Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments);

	/**
	 * Runs, once, an operation the person confirmed: the whole tool call that {@link #call} refused
	 * {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED} with an {@link AgentConfirmation}, replayed. The id must be the
	 * principal's, pending and unexpired, and for this tool with these arguments (the same names and values, in any
	 * order) on the conversation the call named, which must not have changed since the person was asked; anything
	 * else, a second use included, is refused {@code confirmationExpired}. Else the operation runs as {@link #call}
	 * would run it, through the same gate, with what the person confirmed allowed, and the confirmation is used up
	 * whatever it answers. Should the replay reach a further operation that needs the person, it is held again, with a
	 * new confirmation, as {@link #call} holds it.
	 *
	 * <p>An id that a task run keeps ({@link TaskRunner#isRunWait}) is the run's: the confirmation resumes the run
	 * ({@link TaskRunner#confirm}) where it waited, the request carrying the run's {@code taskRun}, and answers as
	 * {@code runTask} does. It too must be for the tool and arguments it was issued for, else
	 * {@code confirmationExpired}.
	 *
	 * <p>Preconditions and the transactions are as for {@link #call}.
	 *
	 * @param principal the agent; never {@code null}
	 * @param id the confirmation's id, as the person's answer carried it back; never {@code null}
	 * @param tool the tool's name, as the refused call named it; never {@code null}
	 * @param arguments the tool's arguments, as the refused call gave them, {@code confirmed: true} included; never
	 * 			{@code null}. Arguments the operation refuses, such as a delete without {@code confirmed}, still use up
	 * 			the confirmation.
	 * @return the result, or a refusal (see {@link AgentAnswer}); never {@code null}
	 * @throws IllegalStateException if the thread's persistence user is not the principal's user
	 * @throws RuntimeException any other failure of the tool, which is not a refusal
	 */
	@Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
									@Nonnull String id,
									@Nonnull String tool,
									@Nonnull Map<String, Object> arguments);

	/**
	 * Answers, once, a question that application code asked during a call, as the person answered it when a transport
	 * asked them (MCP form elicitation): the call refused {@code questionPending} with the question
	 * ({@code pendingQuestion}, {@code asked: true} in its detail), retried by the transport with the answer. An agent
	 * answers through the {@code answer} tool instead, which names the question by its id alone.
	 *
	 * <p>The id must be the principal's pending question on the conversation the call named, unexpired and unused,
	 * asked by this tool with these arguments (the same names and values, in any order), on the conversation's record
	 * as it was when the question was asked; anything else, a second use included, is refused
	 * {@code confirmationExpired}. A code that is not one of the question's buttons that go on is refused
	 * {@code badRequest}, and the question still waits. Else the question is used up, and the call that asked it runs
	 * again as {@link #call} would run it, with every answer given to its questions so far; should it ask again, or
	 * reach an operation that needs the person, it is refused again, as {@link #call} refuses it, for this tool and
	 * these arguments. A {@code null} code (the person declined) uses the question up and runs nothing: the
	 * conversation stays as it was before the call that asked, and its observation is answered.
	 *
	 * <p>An id that a task run keeps ({@link TaskRunner#isRunWait}) is the run's: the answer resumes the run
	 * ({@link TaskRunner#answer}) where it waited, the request carrying the run's {@code taskRun}, and answers as
	 * {@code runTask} does; a {@code null} code fails the run's {@code <ask>} or {@code <find>} so that its
	 * {@code onFailure} runs. It too must be for the tool and arguments it was issued for, else
	 * {@code confirmationExpired}. An agent answers a run's question through the {@code answer} tool without {@code c}.
	 *
	 * <p>Preconditions and the transactions are as for {@link #call}.
	 *
	 * @param principal the agent; never {@code null}
	 * @param id the pending question's id, as the person's answer carried it back; never {@code null}
	 * @param code the code of the button the person chose, or {@code null} if they declined to answer
	 * @param tool the tool's name, as the call that asked named it; never {@code null}
	 * @param arguments the tool's arguments, as the call that asked gave them; never {@code null}
	 * @return the result of the call that asked, run again, or a refusal (see {@link AgentAnswer}); never {@code null}
	 * @throws IllegalStateException if the thread's persistence user is not the principal's user
	 * @throws RuntimeException any other failure of the tool, which is not a refusal
	 */
	@Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
								@Nonnull String id,
								@Nullable String code,
								@Nonnull String tool,
								@Nonnull Map<String, Object> arguments);
}
