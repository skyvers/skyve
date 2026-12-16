package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.AbstractMap.SimpleImmutableEntry;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.UUID;

import org.apache.commons.lang3.exception.ExceptionUtils;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentRateLimitException;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.agent.TaskRunner;
import org.skyve.dialog.Question;
import org.skyve.dialog.Question.Button;
import org.skyve.dialog.QuestionException;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.dialog.DialogsProtocol;
import org.skyve.impl.dialog.DialogsProtocol.Answer;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentWebContext.Asked;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingConfirmation;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingQuestion;
import org.skyve.impl.web.service.agent.AgentWebContext.Replay;
import org.skyve.impl.web.service.agent.ConversationEngine.Opening;
import org.skyve.impl.web.service.agent.PolicyGate.Hold;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's agent service: the tool registry ({@link AgentTools}), the policy gate, the read tools
 * ({@link AgentDiscovery} and {@link AgentQuery}) and the conversation tools ({@link ConversationEngine} on the
 * conversations of {@link AgentConversations}). {@code SkyveContextListener} installs it at startup.
 *
 * <p>The gate, for every call: the thread's persistence user must be the principal's user (fail loudly); the tool must
 * exist and the principal must have its scope ({@value AgentRefusal#NOT_FOUND} otherwise); a {@link SecurityException}
 * from Skyve answers {@value AgentRefusal#SECURITY}, a {@link ConversationEndedException}
 * {@value AgentRefusal#CONVERSATION_ENDED}, and any other {@link MessageException} (validation)
 * {@value AgentRefusal#INVALID} with its messages as plain text. Each call is logged in one line at INFO (a refusal
 * at WARN): the principal's key, the user, the tool, the module and the document or query it named, the conversation's
 * key, the rows read and the milliseconds taken; never a value sent or read.
 *
 * <p>A conversation tool runs on its conversation's own persistence, made the thread's for the call: it begins a
 * transaction, runs the engine as the principal's user, keeps the conversation (committing its transaction) when the
 * operation changed it, else rolls back, then closes that persistence and makes the caller's the thread's again. A
 * refused or failed operation is rolled back and the conversation is not kept, so it stays as it was; the exceptions
 * are an operation held for the person's confirmation (a delete, or a call reaching an action tagged
 * {@code human}), whose pending confirmation is kept, and an operation whose application code asked a question
 * ({@link org.skyve.dialog.Dialogs#ask}), whose pending question is kept. While a question waits, a call that would
 * change the conversation is refused {@value AgentRefusal#QUESTION_PENDING}; its answer (the {@value AgentToolNames#ANSWER}
 * tool, or a person's through {@link #answer}) runs the call that asked again with the answers so far set on the
 * request ({@link DialogsProtocol#setAnswers}).
 *
 * <p>The rate limit is {@link UtilImpl#AGENT_REQUESTS_PER_MINUTE} requests a minute for each user ({@code skyve.json}'s
 * {@code agent.requestsPerMinute}, 120 by default), all of the user's tokens together, counted when a request is
 * authenticated, whatever it then does (a tool call, a tool list, a ping), so that a call counts once. It is a fixed
 * window that starts with the user's first request, in memory on each node: in a cluster the effective limit is the
 * number of nodes times this.
 *
 * <p>Thread-safe: the rate limit's windows are its {@link FixedWindowCounter}'s; the conversations' index and locks
 * are {@link AgentConversations}'; there is no other state.
 */
public class DefaultAgentService implements AgentService {
	/** What a token's principal key starts with, before the token's bizId. */
	private static final String TOKEN_KEY_PREFIX = "token:";
	/** What a user's rate limit key starts with, before the user's customer, a slash and the user's bizId. */
	private static final String USER_KEY_PREFIX = "user:";
	/** The reason a conversation with no persistence fails loudly. */
	private static final String CONVERSATION_PERSISTENCE = "The conversation's persistence";
	/** The most characters of a name an agent sent (a tool, module, document or query) that a log line holds. */
	static final int MAX_LOGGED_NAME = 100;

	/** The log of tokens refused and of tool calls; never a token, or a value sent or read. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultAgentService.class);

	/**
	 * Each user's requests in the current minute. Users are as many as the database holds, so the counter's cap is
	 * not what bounds its keys.
	 */
	private final FixedWindowCounter requests = new FixedWindowCounter("Agent requests", Integer.MAX_VALUE);

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The token is hashed and looked up with {@link AgentTokens#find(String)} in the thread's transaction,
	 * 			which is then committed; a scope this node does not know (a later version's) is dropped, and a token
	 * 			left with none is refused with a WARN; a {@code write} token's principal holds {@code read} too; the
	 * 			request is counted against its user's rate limit, keyed {@code user:<customer>/<userId>}; its user is
	 * 			resolved with {@code retrieveUser}, as a sign-in resolves it, and {@link AgentTokens#touch(TokenRow)}
	 * 			records its use last. A failure to record the use is logged at WARN
	 * 			with the token's bizId and does not refuse the request: when the token was last used is not part of
	 * 			deciding who the caller is. A refusal is logged with the token's bizId at most, never the token.
	 */
	@Override
	public @Nullable AgentPrincipal authenticate(@Nonnull String token) {
		if ((token.length() != AgentTokens.TOKEN_LENGTH) || (! token.startsWith(AgentTokens.TOKEN_PREFIX))) {
			LOGGER.warn("Agent token refused: it is not a Skyve token");
			return null;
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		TokenRow row = AgentTokens.find(token);
		// end the request's transaction, so that nothing below waits on its connection: the user is read, and the
		// token's use recorded, on connections of their own
		persistence.commit(false);
		if (row == null) {
			LOGGER.warn("Agent token refused: unknown or revoked");
			return null;
		}
		String bizId = row.bizId();
		if (row.expires().getTime() <= System.currentTimeMillis()) {
			LOGGER.warn("Agent token {} refused: expired", bizId);
			return null;
		}
		String scopeCode = row.scope();
		AgentScope scope = scope(scopeCode);
		if (scope == null) {
			String unknown = loggable(scopeCode);
			LOGGER.warn("Agent token {} refused: its scope {} is not one this node knows", bizId, unknown);
			return null;
		}
		String key = TOKEN_KEY_PREFIX + bizId;
		String customerName = row.customerName();
		String userId = row.userId();
		int requestsPerMinute = UtilImpl.AGENT_REQUESTS_PER_MINUTE;
		int retryAfterSeconds = requests.count(USER_KEY_PREFIX + customerName + '/' + userId, requestsPerMinute, System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			LOGGER.warn("Agent token {} refused: its user is over the rate limit", bizId);
			throw new AgentRateLimitException("More than " + requestsPerMinute + " requests a minute; try again in " +
												retryAfterSeconds + " seconds",
												retryAfterSeconds);
		}
		String userName = row.userName();
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		UserImpl user = null;
		try {
			user = repository.retrieveUser(customerName + '/' + userName);
		}
		catch (SecurityException e) {
			// an inactive user, or one with no roles, is refused as one that does not exist
			LOGGER.debug("Agent token {}: {}", bizId, OWASP.sanitiseLog(e.getMessage()));
		}
		if ((user == null) || (! user.getId().equals(userId))) {
			LOGGER.warn("Agent token {} refused: its user does not exist, is inactive, has no roles or was renamed", bizId);
			return null;
		}
		// the public user, or a user with no agent role (agents off for the customer, or not for this user)
		if (ProvidedRepositoryFactory.isPublicUser(user, repository) || (! user.canUseAgents())) {
			LOGGER.warn("Agent token {} refused: its user may not use agents", bizId);
			throw new SecurityException("agents", userName);
		}
		// a sign-in would make the user change it first, before anything else
		if (user.isPasswordChangeRequired()) {
			LOGGER.warn("Agent token {} refused: its user must change their password", bizId);
			throw new SecurityException("agents: change your password in Skyve first", userName);
		}
		String actedBy = "agent token " + row.name() + " (" + bizId.substring(0, 8) + ')';
		user.setActedBy(actedBy);
		try {
			AgentTokens.touch(row);
		}
		catch (RuntimeException e) {
			// what failed, in one line: the update holds the token's bizId and the time, never the token
			LOGGER.warn("Agent token {}: its use could not be recorded: {}", bizId, OWASP.sanitiseLog(e.toString()));
		}
		persistence.setUser(user);
		return new AgentPrincipal(user, key, actedBy, (scope == AgentScope.write) ? Set.of(AgentScope.read, AgentScope.write) : Set.of(scope));
	}

	/**
	 * Returns the scope a token stores, if this node knows it.
	 *
	 * @param code the scope's code, as the token stores it; never {@code null}
	 * @return the scope, or {@code null} if this node knows no scope of that code (a later version's)
	 */
	private static @Nullable AgentScope scope(@Nonnull String code) {
		for (AgentScope scope : AgentScope.values()) {
			if (scope.name().equals(code)) {
				return scope;
			}
		}
		return null;
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
		return AgentTools.tools(principal);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Looks the name up ({@code AgentTools.tool(principal, name)}) and checks its scope, as the gate does, so
	 * 			that a call of a fixed tool reads no task, and a surfaced task's name reads only its own.
	 */
	@Override
	public @Nullable AgentTool tool(@Nonnull AgentPrincipal principal, @Nonnull String name) {
		AgentTool result = AgentTools.tool(principal, name);
		return ((result != null) && principal.scopes().contains(result.scope())) ? result : null;
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull String instructions() {
		return AgentTools.INSTRUCTIONS;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote A refusal by a tool is an {@link AgentRefusal}; Skyve's security, ended conversation and validation
	 * 			exceptions are answered as refusals too; any other exception propagates to the transport. The call is
	 * 			not counted against the rate limit: its request was, when it was authenticated.
	 */
	@Override
	public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return gate(principal, tool, arguments, null);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The confirmation is checked in the conversation, held by this request: its id (compared in constant
	 * 			time), its expiry, the tool and the digest of the arguments ({@link #digest(Map)}) of the call it
	 * 			holds, and the record and optimistic lock it was asked for. It is then cleared and the conversation
	 * 			kept, before the call runs again, so that it is used up whatever the call answers. Any change kept to
	 * 			the conversation after the person was asked clears the confirmation, so that the call is replayed on
	 * 			the state the person saw.
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return gate(principal, tool, arguments, new Reply(id, false, null));
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The question is checked in the conversation, held by this request, as a confirmation is (see
	 * 			{@link #confirm}), and its code against the question's buttons; it is then cleared and the conversation
	 * 			kept before the call runs again, so that it is used up whatever the call answers. The answers are set on
	 * 			the request through {@link DialogsProtocol#setAnswers}, never read from its parameters.
	 */
	@Override
	public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nullable String code,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return gate(principal, tool, arguments, new Reply(id, true, code));
	}

	/**
	 * What a call carries back from an earlier call's refusal: the person's confirmation of a held call, or the
	 * person's answer to a question.
	 *
	 * @param id the confirmation's or pending question's id; never {@code null}
	 * @param question {@code true} for an answer to a question, {@code false} for a confirmation
	 * @param code the code of the button the person chose, or {@code null} for a confirmation or a declined question
	 */
	record Reply(@Nonnull String id, boolean question, @Nullable String code) {
		/**
		 * Returns the reply as text without its id, so that logging or printing it never shows the id.
		 *
		 * @return whether it answers a question, and its code; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "Reply[question=" + question + ", code=" + code + ']';
		}
	}

	/**
	 * Runs one tool through the gate, as {@link #call}, {@link #confirm} or {@link #answer}.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool's name; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for a call
	 * @return the result, or a refusal; never {@code null}
	 * @throws IllegalStateException if the thread's persistence user is not the principal's user
	 */
	private static @Nonnull AgentAnswer gate(@Nonnull AgentPrincipal principal,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nullable Reply reply) {
		if (AbstractPersistence.get().getUser() != principal.user()) {
			throw new IllegalStateException("The thread's persistence user is not the agent's user");
		}
		long started = System.currentTimeMillis();
		AgentAnswer result = null;
		AgentTool agentTool = null;
		try {
			agentTool = AgentTools.tool(principal, tool);
			AgentScope scope = (agentTool == null) ? null : agentTool.scope();
			if ((agentTool == null) || (! principal.scopes().contains(scope))) {
				throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no tool " + tool);
			}
			boolean surfaced = SurfacedTasks.isSurfaced(agentTool);
			String runWait = runWait(principal, tool, arguments, reply);
			if (runWait != null) {
				result = resumeRun(principal, tool, arguments, reply, runWait);
			}
			else if ((reply != null) &&
						((scope != AgentScope.write) || isTaskTool(tool) || surfaced || AgentToolNames.DRAFT_TASK.equals(tool) ||
							isRunAnswer(tool, arguments))) {
				// a reply to a task run's wait that the runner no longer keeps (issued by runTask, endTask, a surfaced
				// task's tool or an answer without c), or to a call that never waits (a read tool, or draftTask)
				throw expired(reply.question());
			}
			else if ((reply == null) && isRunAnswer(tool, arguments)) {
				// an answer without c is for a task run's question, which the runner no longer keeps
				throw expired(true);
			}
			else if (AgentToolNames.RUN_TASK.equals(tool)) {
				result = runTask(principal, arguments);
			}
			else if (AgentToolNames.END_TASK.equals(tool)) {
				result = endTask(principal, arguments);
			}
			else if (AgentToolNames.DRAFT_TASK.equals(tool)) {
				result = new AgentAnswer(AgentDrafts.draftTask(principal, arguments), null, null);
			}
			else if (surfaced) {
				result = SurfacedTasks.run(principal, agentTool, arguments);
			}
			else {
				Map<String, Object> answer = (scope == AgentScope.write) ?
												converse(principal, tool, arguments, reply) :
												run(principal, tool, arguments);
				result = new AgentAnswer(answer, null, null);
			}
		}
		catch (RuntimeException e) {
			result = refusal(e, replying(tool, reply));
		}
		finally {
			log(principal, tool, agentTool, arguments, result, System.currentTimeMillis() - started);
		}
		bindRunWait(principal, tool, arguments, result);
		AgentSessionLog.recordCall(principal, tool, arguments, reply, result);
		return result;
	}

	/**
	 * Returns the id of the task run's wait a call replies to, if the task runner keeps it for the principal: the
	 * person's confirmation or answer the call carries, or the {@value AgentToolNames#ANSWER} tool's {@code id} when it
	 * names no conversation ({@code c}).
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for a call
	 * @return the id, or {@code null} when the call replies to no wait the runner keeps
	 */
	private static @Nullable String runWait(@Nonnull AgentPrincipal principal,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments,
											@Nullable Reply reply) {
		String id = null;
		if (reply != null) {
			id = reply.id();
		}
		else if (isRunAnswer(tool, arguments) && (arguments.get(AgentToolNames.ID_KEY) instanceof String answered)) {
			id = answered;
		}
		return ((id != null) && EXT.getTaskRunner().isRunWait(principal.key(), id)) ? id : null;
	}

	/**
	 * Resumes a task run that waits, through the task runner: the person's confirmation ({@link TaskRunner#confirm}),
	 * the person's answer, or the agent's {@value AgentToolNames#ANSWER} ({@link TaskRunner#answer}).
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for the agent's answer
	 * @param id the wait's id, which the runner keeps; never {@code null}
	 * @return the runner's answer; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for an {@value AgentToolNames#ANSWER} with other arguments
	 * 			than {@code id} and {@code code}, or with no code
	 */
	private static @Nonnull AgentAnswer resumeRun(@Nonnull AgentPrincipal principal,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													@Nullable Reply reply,
													@Nonnull String id) {
		TaskRunner runner = EXT.getTaskRunner();
		if (reply == null) {
			AgentTools.refuseOtherArguments(arguments, AgentToolNames.ID_KEY, AgentToolNames.CODE_KEY);
			return runner.answer(principal, id, AgentTools.requiredString(arguments, AgentToolNames.CODE_KEY), tool, arguments);
		}
		return reply.question() ?
				runner.answer(principal, id, reply.code(), tool, arguments) :
				runner.confirm(principal, id, tool, arguments);
	}

	/**
	 * Indicates whether a call is the {@value AgentToolNames#ANSWER} of a task run's question: one that names no
	 * conversation ({@code c}).
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @return {@code true} if it is
	 */
	private static boolean isRunAnswer(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return AgentToolNames.ANSWER.equals(tool) && (! arguments.containsKey(AgentToolNames.CONVERSATION_KEY));
	}

	/**
	 * Indicates whether a tool is one of the task runner's, whose answers a person confirms or answers only through the
	 * runner.
	 *
	 * @param tool the tool; never {@code null}
	 * @return {@code true} for {@value AgentToolNames#RUN_TASK} and {@value AgentToolNames#END_TASK}
	 */
	private static boolean isTaskTool(@Nonnull String tool) {
		return AgentToolNames.RUN_TASK.equals(tool) || AgentToolNames.END_TASK.equals(tool);
	}

	/**
	 * Binds a task run's wait that a call's answer issued to that call, its tool and the digest of its arguments, so
	 * that the runner takes the person's reply only when it retries that call (seam decision S-2).
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the call's answer, or {@code null} if it threw
	 */
	private static void bindRunWait(@Nonnull AgentPrincipal principal,
									@Nonnull String tool,
									@Nonnull Map<String, Object> arguments,
									@Nullable AgentAnswer result) {
		if (result == null) {
			return;
		}
		AgentConfirmation confirmation = result.confirmation();
		AgentQuestion question = result.question();
		String id = null;
		if (confirmation != null) {
			id = confirmation.id();
		}
		else if (question != null) {
			id = question.id();
		}
		if (id != null) {
			TaskRuns.bind(principal.key(), id, tool, digest(arguments));
		}
	}

	/**
	 * Ends a previewed task run through the task runner ({@link TaskRunner#end}): one counted request.
	 *
	 * @param principal the agent; never {@code null}
	 * @param arguments {@code run} and {@code commit}; never {@code null}
	 * @return the runner's answer; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a missing run or commit, or other arguments
	 */
	private static @Nonnull AgentAnswer endTask(@Nonnull AgentPrincipal principal, @Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.RUN_KEY, AgentToolNames.COMMIT_KEY);
		String run = AgentTools.requiredString(arguments, AgentToolNames.RUN_KEY);
		if (arguments.get(AgentToolNames.COMMIT_KEY) == null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "endTask needs commit: true to run the rest, false to discard");
		}
		return EXT.getTaskRunner().end(principal, run, AgentTools.optionalBoolean(arguments, AgentToolNames.COMMIT_KEY));
	}

	/**
	 * Runs {@value AgentToolNames#RUN_TASK} through the task runner ({@link EXT#getTaskRunner()}): one counted request,
	 * whose engine calls the runner's own budget bounds.
	 *
	 * @param principal the agent; never {@code null}
	 * @param arguments {@code task} and an optional {@code inputs} object; never {@code null}
	 * @return the runner's answer; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a missing task, inputs that are not an object, or other
	 * 			arguments
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull AgentAnswer runTask(@Nonnull AgentPrincipal principal, @Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.TASK_KEY, AgentToolNames.INPUTS_KEY);
		String task = AgentTools.requiredString(arguments, AgentToolNames.TASK_KEY);
		Object inputs = arguments.get(AgentToolNames.INPUTS_KEY);
		if ((inputs != null) && (! (inputs instanceof Map<?, ?>))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The inputs must be an object of the task's inputs by name");
		}
		return EXT.getTaskRunner().run(principal, task, (inputs == null) ? Map.of() : (Map<String, Object>) inputs);
	}

	/**
	 * What a call replies to, which decides how its refusal answers an ended conversation.
	 */
	enum Replying {
		/** A call that replies to nothing. */
		NOTHING,
		/** A call carrying the person's confirmation of a hold. */
		CONFIRMATION,
		/** An answer to a question: the person's, or the {@value AgentToolNames#ANSWER} tool's. */
		QUESTION
	}

	/**
	 * Returns what a call replies to, for its refusal: a question, for an answer the person gave or an
	 * {@value AgentToolNames#ANSWER} call (which names its question in its arguments); a hold, for a confirmation; or
	 * nothing, for any other call.
	 *
	 * @param tool the tool called; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for none
	 * @return what the call replies to; never {@code null}
	 */
	private static @Nonnull Replying replying(@Nonnull String tool, @Nullable Reply reply) {
		if (reply != null) {
			return reply.question() ? Replying.QUESTION : Replying.CONFIRMATION;
		}
		return AgentToolNames.ANSWER.equals(tool) ? Replying.QUESTION : Replying.NOTHING;
	}

	/**
	 * Answers an exception of a tool as its refusal: an {@link AgentRefusal} as it is (a
	 * {@value AgentRefusal#CONVERSATION_ENDED} during a confirmation or an answer as
	 * {@value AgentRefusal#CONFIRMATION_EXPIRED}, as the confirmation or question has expired with its conversation); a
	 * {@link SecurityException} as {@value AgentRefusal#SECURITY}; a {@link ConversationEndedException} that application
	 * code threw as any ended conversation answers; and Skyve's other messages as {@link #invalid(MessageException)};
	 * each as plain text.
	 *
	 * @param e the exception; never {@code null}
	 * @param replying what the call replies to ({@link #replying}); never {@code null}
	 * @return the refusal; never {@code null}
	 * @throws RuntimeException the exception itself, if it is none of these
	 */
	static @Nonnull AgentAnswer refusal(@Nonnull RuntimeException e, @Nonnull Replying replying) {
		if (e instanceof AgentRefusal agentRefusal) {
			AgentRefusal refusal = ((replying != Replying.NOTHING) && AgentRefusal.CONVERSATION_ENDED.equals(agentRefusal.getCode())) ?
										expired(replying == Replying.QUESTION) :
										agentRefusal;
			return new AgentAnswer(null,
									refusal.getCode(),
									refusal.getMessage(),
									refusal.getDetail(),
									refusal.getConfirmation(),
									refusal.getQuestion());
		}
		if (e instanceof SecurityException) {
			return new AgentAnswer(null, AgentRefusal.SECURITY, e.getMessage());
		}
		if (e instanceof ConversationEndedException) {
			return refusal(AgentConversations.ended(), replying);
		}
		if (e instanceof MessageException messages) {
			return invalid(messages);
		}
		throw e;
	}

	/**
	 * Answers Skyve's messages, such as a validation failure, as {@value AgentRefusal#INVALID}: the first message as
	 * the refusal's message and every message under {@value AgentRefusal#MESSAGES_KEY}, each as plain text, as Skyve's
	 * messages are markup and an agent reads text.
	 *
	 * @param exception the exception; never {@code null}
	 * @return the refusal; never {@code null}
	 */
	static @Nonnull AgentAnswer invalid(@Nonnull MessageException exception) {
		List<Message> messages = exception.getMessages();
		List<String> texts = new ArrayList<>(messages.size());
		for (Message message : messages) {
			texts.add(OWASP.messageText(message.getText()));
		}
		Map<String, Object> detail = new LinkedHashMap<>(2);
		detail.put(AgentRefusal.MESSAGES_KEY, texts);
		String message = texts.isEmpty() ? "The request is not valid" : texts.get(0);
		return new AgentAnswer(null, AgentRefusal.INVALID, message, detail, null, null);
	}

	/**
	 * Runs a conversation tool on its conversation (see {@link #conversation}); when the operation opens a record in a
	 * new conversation, as a list grid's zoom or add does unless the grid continues the conversation, then opens it
	 * (after the first conversation's call has ended, so that the call still holds one connection at a time) and
	 * answers the new conversation's observation, with {@value AgentToolNames#OPENED_FROM_KEY} naming the first.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the conversation tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for a call
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Map<String, Object> converse(@Nonnull AgentPrincipal principal,
															@Nonnull String tool,
															@Nonnull Map<String, Object> arguments,
															@Nullable Reply reply) {
		Conversed first = conversation(principal, tool, arguments, reply, null);
		Opening opening = first.opening();
		if (opening == null) {
			return first.result();
		}
		Map<String, Object> result = conversation(principal, AgentToolNames.OPEN, arguments, null, opening).result();
		result.put(AgentToolNames.OPENED_FROM_KEY, arguments.get(AgentToolNames.CONVERSATION_KEY));
		return result;
	}

	/**
	 * What a call on a conversation answered: its result, or the record it opens in a new conversation.
	 *
	 * @param result the tool's result; never {@code null}
	 * @param opening the record to open in a new conversation, or {@code null} for none
	 */
	private record Conversed(@Nonnull Map<String, Object> result, @Nullable Opening opening) {}

	/**
	 * Runs a conversation tool on its conversation: rolls back the caller's transaction, which has nothing left to do,
	 * so that the call holds one database connection; opens a conversation, or holds and resumes the principal's; runs
	 * the operation in the conversation's own transaction, as the principal's user, with the principal's task run (if
	 * any) for every audit row the operation writes; keeps the conversation when the operation changed it (or ends it
	 * when it ended: a cancel, or a delete or ok of the record), else rolls back; then closes the conversation's
	 * persistence, releases the conversation, and makes the caller's persistence the thread's again, whatever failed
	 * before.
	 *
	 * <p>A refusal or failure rolls back and leaves the conversation as it was, except a call held for the person's
	 * confirmation, whose pending confirmation is kept and answered as an {@link AgentConfirmation}; a call whose
	 * application code asked a question, whose pending question is kept and refused
	 * {@value AgentRefusal#QUESTION_PENDING}; and a refusal that ended the conversation (the record below a list grid's
	 * record left is gone, or the user may no longer read it), which forgets it.
	 *
	 * <p>Each call starts with no answers on the request and leaves none, and the request askable only while an
	 * operation the engine marks runs ({@link DialogsProtocol}): a request's own answers parameter never answers an
	 * agent's question.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the conversation tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for a call
	 * @param opening the record to open in a new conversation, which only the engine's answer gives, or {@code null}
	 * 			to run the tool
	 * @return the tool's result or the record to open; never {@code null}
	 * @throws AgentRefusal for the tool's refusals; {@value AgentRefusal#CONFIRMATION_EXPIRED} for a confirmation or an
	 * 			answer that is not for the conversation's pending one (and the caller answers one for a conversation
	 * 			that cannot be resumed so too); {@value AgentRefusal#QUESTION_PENDING} for a call that asked, or that
	 * 			would change the conversation while a question waits
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Conversed conversation(@Nonnull AgentPrincipal principal,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													@Nullable Reply reply,
													@Nullable Opening opening) {
		String principalKey = principal.key();
		boolean opens = AgentToolNames.OPEN.equals(tool);
		String webId = opens ? null : AgentTools.requiredString(arguments, AgentToolNames.CONVERSATION_KEY);
		String key = (webId == null) ? UUID.randomUUID().toString() : AgentConversations.key(webId);
		AbstractPersistence caller = AbstractPersistence.get();
		// the caller's work is done once the agent is authenticated: end its transaction, and with it its connection,
		// so that the call holds one connection, the conversation's
		caller.rollback();
		AbstractPersistence conversation = null;
		boolean kept = false;
		AgentConversations.lock(key);
		try {
			AgentWebContext context;
			if (webId == null) {
				context = new AgentWebContext(key, principalKey);
				context.setConversation(AbstractPersistence.newInstance());
			}
			else {
				context = AgentConversations.get(principalKey, webId);
			}
			conversation = Objects.requireNonNull(context.getConversation(), CONVERSATION_PERSISTENCE);
			conversation.setForThread();
			conversation.begin();
			User user = principal.user();
			conversation.setUser(user);
			DialogsProtocol.unmarkAskable();
			Run run = prepare(context, tool, arguments, reply);
			ConversationEngine engine = new ConversationEngine(user, context, conversation, (run == null) ? Map.of() : run.confirmed(), principal.taskRun());
			if (run == null) {
				// a declined question: nothing runs, and the conversation is as it was before the call that asked
				return new Conversed(engine.observe(), null);
			}
			DialogsProtocol.setAnswers(run.answers());
			Map<String, Object> result;
			try {
				result = (opening == null) ? run(engine, run.tool(), run.arguments()) : open(engine, opening);
			}
			catch (AgentRefusal e) {
				Hold hold = engine.getHold();
				if (hold != null) {
					if (context.isCycled()) {
						// what the application committed cannot be rolled back, so the person cannot be asked about the
						// call as it was: fail loudly, as a question there does
						throw new IllegalStateException("The call reached an action tagged human after application code " +
															"committed the conversation (cacheConversationAndCycleTransaction): " +
															"it cannot be held for the person",
														e);
					}
					kept = true;
					throw hold(context, conversation, Objects.requireNonNull(webId, "A held call's conversation"), tool, arguments, hold, e, run.replay(tool));
				}
				if (engine.isEnded()) {
					// the record below a list grid's record left is gone or unreadable, so the conversation cannot go on
					AgentConversations.remove(principalKey, key);
				}
				throw e;
			}
			catch (RuntimeException e) {
				// a question may arrive wrapped, as application code's checked exceptions are, or in its own exception
				QuestionException question = ExceptionUtils.throwableOfType(e, QuestionException.class);
				if (question == null) {
					throw e;
				}
				// the record the question is about, as the call has it when it asks, before the rollback
				Asked asked = asked(question, engine.title());
				kept = true;
				throw ask(context, conversation, Objects.requireNonNull(webId, "A question's conversation"), tool, arguments, run, asked);
			}
			Opening next = engine.getOpening();
			if (next != null) {
				// the conversation is left as it was: its call only decided what to open
				return new Conversed(Map.of(), next);
			}
			kept = keep(tool, engine, context, conversation);
			return new Conversed(result, null);
		}
		finally {
			// nested, so that the conversation is released and the caller's persistence restored even if ending the
			// conversation's transaction fails
			try {
				DialogsProtocol.unmarkAskable();
				DialogsProtocol.setAnswers(List.of());
				if (conversation != null) {
					end(conversation, kept);
				}
			}
			finally {
				try {
					AgentConversations.unlock(key);
				}
				finally {
					caller.setForThread();
				}
			}
		}
	}

	/**
	 * Ends a call's transaction on its conversation, and closes the conversation's persistence: rolls back what the
	 * call did unless the conversation was kept or ended (which committed it), clears the audit context, and closes,
	 * even if the rollback fails.
	 *
	 * @param conversation the conversation's persistence; never {@code null}
	 * @param kept {@code true} if the conversation was kept, ended, held for the person's confirmation or left with a
	 * 			pending question
	 */
	private static void end(@Nonnull AbstractPersistence conversation, boolean kept) {
		try {
			if (! kept) {
				conversation.rollback();
			}
		}
		finally {
			conversation.setAuditContext(null, null, null);
			conversation.commit(true);
		}
	}

	/**
	 * Keeps a held call's pending confirmation, and nothing else of the call: rolls the call back and keeps the
	 * conversation as it was cached before the call, with the confirmation bound to the tool, a digest of the
	 * arguments, and the record and optimistic lock as cached. The cached copy, because the call may have half changed
	 * its own copy.
	 *
	 * @param context the call's conversation; never {@code null}
	 * @param conversation the call's persistence; never {@code null}
	 * @param webId the conversation's web id, as the call named it; never {@code null}
	 * @param tool the held call's tool; never {@code null}
	 * @param arguments the held call's arguments; never {@code null}
	 * @param hold what the engine holds for the person; never {@code null}
	 * @param refusal the engine's {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} refusal; never {@code null}
	 * @param replay what the confirmation runs in place of the held call (the call that asked a question, with its
	 * 			answers), or {@code null} to run the held call itself
	 * @return the refusal to answer, with the person's confirmation; never {@code null}
	 */
	private static @Nonnull AgentRefusal hold(@Nonnull AgentWebContext context,
												@Nonnull AbstractPersistence conversation,
												@Nonnull String webId,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nonnull Hold hold,
												@Nonnull AgentRefusal refusal,
												@Nullable Replay replay) {
		AgentWebContext before = cachedBefore(context, conversation, webId);
		try {
			Bean cached = before.getCurrentBean();
			PendingConfirmation pending = new PendingConfirmation(UUID.randomUUID().toString(),
																	tool,
																	digest(arguments),
																	hold.operations(),
																	cached.getBizId(),
																	lockText(cached),
																	System.currentTimeMillis() + PolicyGate.CONFIRMATION_MILLIS,
																	hold.message(),
																	hold.title(),
																	replay);
			before.setPendingConfirmation(pending);
			AgentConversations.put(before);
			return new AgentRefusal(Objects.requireNonNull(refusal.getMessage()),
									new AgentConfirmation(pending.id(), pending.message(), pending.title(), pending.operations()));
		}
		finally {
			closeCopy(before);
		}
	}

	/**
	 * Rolls a refused call back and reads its conversation again as it was cached before the call, for the caller to
	 * keep what the call leaves for the person or the agent (a pending confirmation or question) on that copy and
	 * nothing else of the call: the cached copy, because the call may have half changed its own. The caller closes the
	 * copy ({@link #closeCopy}).
	 *
	 * @param context the call's conversation; never {@code null}
	 * @param conversation the call's persistence; never {@code null}
	 * @param webId the conversation's web id, as the call named it; never {@code null}
	 * @return the copy, as cached before the call; never {@code null}
	 */
	private static @Nonnull AgentWebContext cachedBefore(@Nonnull AgentWebContext context,
															@Nonnull AbstractPersistence conversation,
															@Nonnull String webId) {
		conversation.rollback();
		return AgentConversations.get(context.getPrincipalKey(), webId);
	}

	/**
	 * Closes the session of a copy read by {@link #cachedBefore}, which was never begun; the call's persistence is
	 * closed by the caller of the call.
	 *
	 * @param before the copy; never {@code null}
	 */
	private static void closeCopy(@Nonnull AgentWebContext before) {
		Objects.requireNonNull(before.getConversation(), CONVERSATION_PERSISTENCE).commit(true);
	}

	/**
	 * Ends or keeps a conversation after its tool answered: an operation that ended the conversation commits (a delete
	 * or ok of the record) or rolls back (a cancel), and forgets the conversation; otherwise the conversation is kept if
	 * it changed (a cancel, ok or delete of a list grid's record opened in it goes back to the record below), clearing
	 * a pending confirmation, which is for the conversation as the person saw it, and a pending question.
	 *
	 * @param tool the conversation tool; never {@code null}
	 * @param engine the conversation's engine; never {@code null}
	 * @param context the conversation; never {@code null}
	 * @param conversation the conversation's persistence; never {@code null}
	 * @return {@code true} if the request's work is kept (committed, or the conversation put), {@code false} if it is
	 * 			to be rolled back
	 */
	private static boolean keep(@Nonnull String tool,
								@Nonnull ConversationEngine engine,
								@Nonnull AgentWebContext context,
								@Nonnull AbstractPersistence conversation) {
		if (engine.isEnded()) {
			if (AgentToolNames.CANCEL.equals(tool)) {
				conversation.rollback();
			}
			conversation.commit(false);
			AgentConversations.remove(context.getPrincipalKey(), context.getKey());
			return true;
		}
		if (engine.isChanged()) {
			context.setPendingConfirmation(null);
			context.setPendingQuestion(null);
			AgentConversations.put(context);
			return true;
		}
		return false;
	}

	/**
	 * Uses up the person's confirmation of a held call: the conversation's pending confirmation must have the id, be
	 * unexpired, be for this tool and these arguments, and be for the conversation's record as it was when the
	 * confirmation was asked for. It is then cleared and the conversation kept, so that it cannot be used again
	 * whatever the call answers, and a new transaction is begun for the call.
	 *
	 * @param context the conversation, its persistence begun; never {@code null}
	 * @param id the confirmation's id, as the person's answer carried it back; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @return the confirmation used: what the person confirmed (how many times the call may now run each held
	 * 			operation, by its key) and what it runs; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CONFIRMATION_EXPIRED} if the conversation has no such pending
	 * 			confirmation
	 */
	private static @Nonnull PendingConfirmation useConfirmation(@Nonnull AgentWebContext context,
																	@Nonnull String id,
																	@Nonnull String tool,
																	@Nonnull Map<String, Object> arguments) {
		PendingConfirmation pending = context.getPendingConfirmation();
		if ((pending == null) ||
				(! isFor(pending.id(), pending.bizId(), pending.bizLock(), id, context.getCurrentBean())) ||
				(System.currentTimeMillis() >= pending.expires()) ||
				(! pending.tool().equals(tool)) ||
				(! pending.digest().equals(digest(arguments)))) {
			throw expired(false);
		}
		context.setPendingConfirmation(null);
		AgentConversations.put(context);
		Objects.requireNonNull(context.getConversation(), CONVERSATION_PERSISTENCE).begin();
		return pending;
	}

	/**
	 * Returns whether a pending confirmation or question is the one a call names, on the conversation's record as it
	 * was when the person or agent was asked: the same id (compared in constant time), the same bizId, and the same
	 * optimistic lock.
	 *
	 * @param pendingId the pending confirmation's or question's id; never {@code null}
	 * @param pendingBizId the bizId of the record when it was asked; never {@code null}
	 * @param pendingLock the record's optimistic lock when it was asked, or {@code null} for a record never saved
	 * @param id the id the call names; never {@code null}
	 * @param bean the conversation's record now; never {@code null}
	 * @return {@code true} if it is the one named, on the record unchanged
	 */
	private static boolean isFor(@Nonnull String pendingId,
									@Nonnull String pendingBizId,
									@Nullable String pendingLock,
									@Nonnull String id,
									@Nonnull Bean bean) {
		return MessageDigest.isEqual(pendingId.getBytes(StandardCharsets.UTF_8), id.getBytes(StandardCharsets.UTF_8)) &&
				pendingBizId.equals(bean.getBizId()) &&
				Objects.equals(pendingLock, lockText(bean));
	}

	/**
	 * What a call runs: its own tool and arguments, or, for a confirmation or an answer, the call that asked a
	 * question, with the answers to set on the request and what the person confirmed.
	 *
	 * @param tool the tool to run; never {@code null}
	 * @param arguments its arguments; never {@code null}
	 * @param answers the answers to its questions so far, in order; never {@code null}
	 * @param confirmed what the person confirmed for it, by operation key; never {@code null}
	 */
	private record Run(@Nonnull String tool,
						@Nonnull Map<String, Object> arguments,
						@Nonnull List<Answer> answers,
						@Nonnull Map<String, Integer> confirmed) {
		/**
		 * Returns what a confirmation of this run, held for the person, runs in place of the held call.
		 *
		 * @param called the tool of the call the agent made; never {@code null}
		 * @return the call that asked with its answers, or {@code null} when the run is the call itself with no answers
		 */
		@Nullable Replay replay(@Nonnull String called) {
			return (tool.equals(called) && answers.isEmpty()) ? null : replayOf(this);
		}
	}

	/**
	 * Decides what a call runs, using up the confirmation or question it answers, before the engine runs it.
	 *
	 * <ul>
	 * <li>A confirmation ({@link #confirm}) is used up as {@link #useConfirmation} says; the call runs what it holds.</li>
	 * <li>An answer ({@link #answer}, or the {@value AgentToolNames#ANSWER} tool) is used up as {@link #useQuestion} says; the
	 * call that asked runs again with every answer so far, or, if the answer declines, nothing runs.</li>
	 * <li>Any other call runs itself, unless a question waits and the tool would change the conversation
	 * ({@link #refuseWhileAsking}). A {@value AgentToolNames#CANCEL} drops a waiting question with what it cancels.</li>
	 * </ul>
	 *
	 * @param context the conversation, its persistence begun; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carries, or {@code null} for a call
	 * @return what to run, or {@code null} for a declined question, which runs nothing
	 * @throws AgentRefusal {@value AgentRefusal#QUESTION_PENDING} while a question waits;
	 * 			{@value AgentRefusal#CONFIRMATION_EXPIRED} for a confirmation or answer that is not for a pending one;
	 * 			{@value AgentRefusal#BAD_REQUEST} for an answer that is not one of the question's buttons
	 */
	private static @Nullable Run prepare(@Nonnull AgentWebContext context,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments,
											@Nullable Reply reply) {
		if ((reply != null) && reply.question()) {
			// the person answered by the transport retrying the call that asked: it must be that call
			PendingQuestion question = waitingQuestion(context, reply.id());
			if ((! question.tool().equals(tool)) || (! question.digest().equals(digest(arguments)))) {
				throw expired(true);
			}
			String code = reply.code();
			useQuestion(context, question, code, true);
			return answered(context, question, code, true);
		}
		if ((reply == null) && AgentToolNames.ANSWER.equals(tool)) {
			AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.ID_KEY, AgentToolNames.CODE_KEY);
			String code = AgentTools.requiredString(arguments, AgentToolNames.CODE_KEY);
			PendingQuestion question = waitingQuestion(context, AgentTools.requiredString(arguments, AgentToolNames.ID_KEY));
			useQuestion(context, question, code, false);
			return answered(context, question, code, false);
		}
		refuseWhileAsking(context, tool);
		if (reply == null) {
			return new Run(tool, arguments, List.of(), Map.of());
		}
		PendingConfirmation confirmation = useConfirmation(context, reply.id(), tool, arguments);
		Replay replay = confirmation.replay();
		return (replay == null) ?
				new Run(tool, arguments, List.of(), confirmation.operations()) :
				new Run(replay.tool(), arguments(replay), replay.answers(), confirmation.operations());
	}

	/**
	 * Refuses a call that would change the conversation while a question waits, as the browser's dialog is modal: only
	 * {@value AgentToolNames#OBSERVE}, {@value AgentToolNames#GET}, {@value AgentToolNames#FIND}, {@value AgentToolNames#ROWS},
	 * {@value AgentToolNames#DOWNLOAD} and {@value AgentToolNames#CANCEL} work (and the answer). A cancel drops the question, which goes with what it cancels;
	 * a refused cancel is rolled back, and the question with it.
	 *
	 * @param context the conversation; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#QUESTION_PENDING} with the question, {@code asked: false}
	 */
	private static void refuseWhileAsking(@Nonnull AgentWebContext context, @Nonnull String tool) {
		PendingQuestion waiting = context.getWaitingQuestion();
		if (waiting == null) {
			return;
		}
		switch (tool) {
			case AgentToolNames.OBSERVE, AgentToolNames.GET, AgentToolNames.FIND, AgentToolNames.ROWS, AgentToolNames.DOWNLOAD -> {
				// reads work while a question waits
			}
			case AgentToolNames.CANCEL -> context.setPendingQuestion(null);
			default -> throw questionPending(waiting, false);
		}
	}

	/**
	 * Returns what an answer runs: the call that asked, with the answers so far and this one, and what the person
	 * confirmed for it; or nothing, for an answer that declines (none, or a button that ends the call). Logs the answer
	 * with the call it replays, in one line: the principal, the conversation, whether the person answered through the
	 * transport or the agent through the {@value AgentToolNames#ANSWER} tool, the question (its dialogs id, never the
	 * pending question's id), the code chosen and the tool of the call that asked.
	 *
	 * @param context the conversation; never {@code null}
	 * @param question the question answered, used up; never {@code null}
	 * @param code the code of the button chosen, or {@code null} if the person declined
	 * @param person {@code true} if the person answered through the transport ({@link #answer}), {@code false} if the
	 * 			agent answered with the {@value AgentToolNames#ANSWER} tool
	 * @return what to run, or {@code null} to run nothing
	 */
	private static @Nullable Run answered(@Nonnull AgentWebContext context,
											@Nonnull PendingQuestion question,
											@Nullable String code,
											boolean person) {
		Asked asked = question.asked();
		Replay replay = question.replay();
		String replayed = replay.tool();
		String principalKey = OWASP.sanitiseLog(context.getPrincipalKey());
		String conversationKey = OWASP.sanitiseLog(context.getKey());
		String route = person ? "the person" : "the agent";
		String questionId = asked.questionId();
		if ((code == null) || asked.aborts().contains(code)) {
			LOGGER.info("Agent answer by {} in {}: {} declined question {} of {} ({}): nothing runs",
						principalKey, conversationKey, route, questionId, replayed, code);
			return null;
		}
		LOGGER.info("Agent answer by {} in {}: {} answered question {} of {} {}: the call runs again",
					principalKey, conversationKey, route, questionId, replayed, code);
		List<Answer> answers = new ArrayList<>(replay.answers());
		answers.add(new Answer(questionId, code));
		return new Run(replayed, arguments(replay), answers, question.operations());
	}

	/**
	 * Returns the conversation's waiting question that a call answers: it must have the id and be for the
	 * conversation's record as it was when it was asked ({@link #isFor}).
	 *
	 * @param context the conversation, its persistence begun; never {@code null}
	 * @param id the pending question's id, as the call names it; never {@code null}
	 * @return the question; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CONFIRMATION_EXPIRED} if the conversation has no such waiting question
	 */
	private static @Nonnull PendingQuestion waitingQuestion(@Nonnull AgentWebContext context, @Nonnull String id) {
		PendingQuestion result = context.getWaitingQuestion();
		if ((result == null) || (! isFor(result.id(), result.bizId(), result.bizLock(), id, context.getCurrentBean()))) {
			throw expired(true);
		}
		return result;
	}

	/**
	 * Uses up the answer to a waiting question ({@link #waitingQuestion}): the code must be one of its buttons (one
	 * that goes on, for the person's answer, whose form offers only those), or {@code null} for the person's decline.
	 * The question is then cleared and the conversation kept, so that it cannot be used again whatever the call
	 * answers, and a new transaction is begun for the call.
	 *
	 * @param context the conversation, its persistence begun; never {@code null}
	 * @param question the waiting question; never {@code null}
	 * @param code the code of the button chosen, or {@code null} for the person's decline
	 * @param person {@code true} for the person's answer through the transport, {@code false} for the agent's
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a code the question does not take, leaving it waiting
	 */
	private static void useQuestion(@Nonnull AgentWebContext context,
									@Nonnull PendingQuestion question,
									@Nullable String code,
									boolean person) {
		if (code != null) {
			Asked asked = question.asked();
			List<String> buttons = asked.buttons();
			if ((! buttons.contains(code)) || (person && asked.aborts().contains(code))) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The code must be one of the question's buttons " +
																	(person ? agentQuestion(question).goingOn() : buttons));
			}
		}
		context.setPendingQuestion(null);
		AgentConversations.put(context);
		Objects.requireNonNull(context.getConversation(), CONVERSATION_PERSISTENCE).begin();
	}

	/**
	 * Returns what a question asks, as an agent and a person's form read it: its id, the record's title, the question's
	 * title and message as plain text, its buttons' codes, and those of the buttons that end the call.
	 *
	 * @param question the question application code asked; never {@code null}
	 * @param title a short plain-text title of the record the call was on when it asked; never {@code null}
	 * @return what was asked; never {@code null}
	 */
	private static @Nonnull Asked asked(@Nonnull QuestionException question, @Nonnull String title) {
		Question asked = question.getQuestion();
		List<String> buttons = new ArrayList<>(4);
		List<String> aborts = new ArrayList<>(2);
		for (Button button : asked.getButtons()) {
			String code = button.name();
			buttons.add(code);
			if (asked.aborts(button)) {
				aborts.add(code);
			}
		}
		String message = OWASP.messageText(asked.getTitle()) + ": " + OWASP.messageText(asked.getMessage());
		return new Asked(question.getId(), title, message, buttons, aborts);
	}

	/**
	 * Keeps the question a call asked, and nothing else of the call: rolls the call back and keeps the conversation as
	 * it was cached before the call (the cached copy, because the call may have half changed its own), with the
	 * pending question bound as a confirmation is ({@link #hold}): to the call the agent made (its tool and a digest of
	 * its arguments), the record and optimistic lock as cached, and {@link PolicyGate#CONFIRMATION_MILLIS}; holding
	 * what the answer runs again and the answers before this one. Any pending confirmation is cleared: the agent has
	 * moved on from the call it held.
	 *
	 * @param context the call's conversation; never {@code null}
	 * @param conversation the call's persistence; never {@code null}
	 * @param webId the conversation's web id, as the call named it; never {@code null}
	 * @param tool the tool of the call the agent made; never {@code null}
	 * @param arguments the arguments of the call the agent made; never {@code null}
	 * @param run what the call ran: the call that asked, its answers so far, and what the person confirmed; never
	 * 			{@code null}
	 * @param asked what was asked ({@link #asked}); never {@code null}
	 * @return the {@value AgentRefusal#QUESTION_PENDING} refusal to answer, {@code asked: true}; never {@code null}
	 */
	private static @Nonnull AgentRefusal ask(@Nonnull AgentWebContext context,
												@Nonnull AbstractPersistence conversation,
												@Nonnull String webId,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nonnull Run run,
												@Nonnull Asked asked) {
		AgentWebContext before = cachedBefore(context, conversation, webId);
		try {
			Bean cached = before.getCurrentBean();
			PendingQuestion pending = new PendingQuestion(UUID.randomUUID().toString(),
															tool,
															digest(arguments),
															cached.getBizId(),
															lockText(cached),
															System.currentTimeMillis() + PolicyGate.CONFIRMATION_MILLIS,
															replayOf(run),
															run.confirmed(),
															asked);
			before.setPendingQuestion(pending);
			before.setPendingConfirmation(null);
			AgentConversations.put(before);
			return questionPending(pending, true);
		}
		finally {
			closeCopy(before);
		}
	}

	/**
	 * Builds the {@value AgentRefusal#QUESTION_PENDING} refusal of a waiting question.
	 *
	 * @param pending the question; never {@code null}
	 * @param asked {@code true} if the refused call asked it, {@code false} if an earlier call did
	 * @return the refusal, with the question and {@code asked} in its detail; never {@code null}
	 */
	private static @Nonnull AgentRefusal questionPending(@Nonnull PendingQuestion pending, boolean asked) {
		AgentQuestion question = agentQuestion(pending);
		Map<String, Object> detail = new LinkedHashMap<>(4);
		detail.put(AgentRefusal.PENDING_QUESTION_KEY, observed(question));
		detail.put(AgentRefusal.ASKED_KEY, Boolean.valueOf(asked));
		if (asked) {
			return new AgentRefusal("The call asked a question, and waits for its answer: ask your user, then call answer with their choice",
									detail,
									question);
		}
		return new AgentRefusal(AgentRefusal.QUESTION_PENDING, "A question waits for its answer: answer it, or cancel", detail);
	}

	/**
	 * Returns a waiting question as the service's contract gives it to a transport.
	 *
	 * @param pending the question; never {@code null}
	 * @return the question, with the pending question's id; never {@code null}
	 */
	static @Nonnull AgentQuestion agentQuestion(@Nonnull PendingQuestion pending) {
		Asked asked = pending.asked();
		return AgentQuestion.ofButtons(pending.id(), asked.title(), asked.message(), asked.buttons(), asked.aborts());
	}

	/**
	 * Describes a waiting question as an observation and a refusal show it: its {@code id}, {@code title} (the record),
	 * {@code message} (the question), {@code buttons} (the codes to answer with), {@code options} (each choice's
	 * {@code code} and {@code label}) when some choice is labelled other than by its code, as a task run's question is,
	 * and {@code aborts} when some of its buttons end the call.
	 *
	 * @param question the question ({@link #agentQuestion}); never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	static @Nonnull Map<String, Object> observed(@Nonnull AgentQuestion question) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.ID_KEY, question.id());
		result.put(AgentToolNames.TITLE_KEY, question.title());
		result.put(AgentToolNames.MESSAGE_KEY, question.message());
		result.put(AgentToolNames.BUTTONS_KEY, question.buttons());
		List<AgentQuestion.Option> options = question.options();
		for (AgentQuestion.Option option : options) {
			if (! option.code().equals(option.label())) {
				List<Map<String, Object>> labelled = new ArrayList<>(options.size());
				for (AgentQuestion.Option each : options) {
					labelled.add(Map.of(AgentToolNames.CODE_KEY, each.code(), AgentToolNames.LABEL_KEY, each.label()));
				}
				result.put(AgentToolNames.OPTIONS_KEY, labelled);
				break;
			}
		}
		List<String> aborts = question.aborts();
		if (! aborts.isEmpty()) {
			result.put(AgentToolNames.ABORTS_KEY, aborts);
		}
		return result;
	}

	/**
	 * Returns what a confirmation or answer runs again in place of the call carrying it.
	 *
	 * @param run what the call ran; never {@code null}
	 * @return the run's tool, its arguments as JSON text, and its answers; never {@code null}
	 */
	private static @Nonnull Replay replayOf(@Nonnull Run run) {
		return new Replay(run.tool(), JSON.marshall(run.arguments()), run.answers());
	}

	/**
	 * Reads the arguments a replay keeps, as a transport reads a call's.
	 *
	 * @param replay the replay; never {@code null}
	 * @return the arguments; never {@code null}
	 * @throws IllegalStateException if they cannot be read, which the replay's own writing rules out
	 */
	private static @Nonnull Map<String, Object> arguments(@Nonnull Replay replay) {
		try {
			return Objects.requireNonNull(JSON.unmarshall(replay.arguments(), Map.class), "A replay's arguments");
		}
		catch (Exception e) { // JSON.unmarshall declares Exception; replayOf wrote the text from a map, so it reads back
			throw new IllegalStateException("A replay's arguments cannot be read", e);
		}
	}

	/**
	 * Returns a record's optimistic lock as text, as a pending confirmation binds it.
	 *
	 * @param bean the record; never {@code null}
	 * @return the lock's text, or {@code null} for a record never saved
	 */
	private static @Nullable String lockText(@Nonnull Bean bean) {
		OptimisticLock lock = (bean instanceof PersistentBean persistent) ? persistent.getBizLock() : null;
		return (lock == null) ? null : lock.toString();
	}

	/**
	 * Returns a digest of a call's arguments, the same for the same names and values in any order of names: SHA-256,
	 * Base64, of a canonical form in which each object's members are sorted by name, each string is prefixed by its
	 * length, and each number is written as its plain decimal with no trailing zeros.
	 *
	 * @param arguments the arguments, as read from JSON; never {@code null}
	 * @return the digest; never {@code null}
	 */
	static @Nonnull String digest(@Nonnull Map<String, Object> arguments) {
		StringBuilder canonical = new StringBuilder(256);
		canonical(canonical, arguments);
		try {
			byte[] hash = MessageDigest.getInstance("SHA-256").digest(canonical.toString().getBytes(StandardCharsets.UTF_8));
			return Base64.getEncoder().encodeToString(hash);
		}
		catch (NoSuchAlgorithmException e) {
			// every Java platform has SHA-256
			throw new IllegalStateException(e);
		}
	}

	/**
	 * Appends the canonical form of a JSON value (see {@link #digest(Map)}).
	 *
	 * <p>Complexity: O(n log n) time, where n is the number of members, for the sorting.
	 *
	 * @param result what to append to; never {@code null}
	 * @param value a map, list, string, number, boolean or {@code null}
	 */
	private static void canonical(@Nonnull StringBuilder result, @Nullable Object value) {
		if (value instanceof Map<?, ?> map) {
			Map<String, Object> sorted = new TreeMap<>();
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				sorted.put(String.valueOf(entry.getKey()), entry.getValue());
			}
			result.append('{');
			for (Map.Entry<String, Object> entry : sorted.entrySet()) {
				canonical(result, entry.getKey());
				canonical(result, entry.getValue());
			}
			result.append('}');
		}
		else if (value instanceof List<?> list) {
			result.append('[');
			for (Object item : list) {
				canonical(result, item);
			}
			result.append(']');
		}
		else if (value instanceof String string) {
			result.append('s').append(string.length()).append(':').append(string);
		}
		else if (value instanceof Number number) {
			result.append('n').append(new BigDecimal(number.toString()).stripTrailingZeros().toPlainString()).append(';');
		}
		else {
			// a boolean or null
			result.append('b').append(value).append(';');
		}
	}

	/**
	 * Builds the refusal of a confirmation, or an answer to a question, that is unknown, used, expired, or not the
	 * principal's or the call's.
	 *
	 * @param question {@code true} for an answer to a question, {@code false} for a confirmation
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentRefusal expired(boolean question) {
		return new AgentRefusal(AgentRefusal.CONFIRMATION_EXPIRED,
								question ?
									"The question has expired, was answered, or is not this conversation's: call again to be asked again" :
									"The confirmation has expired or was used: ask again");
	}

	/**
	 * Runs a conversation tool's operation on the engine.
	 *
	 * @param engine the engine on the conversation; never {@code null}
	 * @param tool the conversation tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Map<String, Object> run(@Nonnull ConversationEngine engine,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments) {
		try {
			return switch (tool) {
				case AgentToolNames.OPEN -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, Bean.DOCUMENT_ID);
					yield engine.open(AgentTools.requiredString(arguments, AgentToolNames.MODULE_KEY),
										AgentTools.requiredString(arguments, AgentToolNames.DOCUMENT_KEY),
										AgentTools.optionalString(arguments, Bean.DOCUMENT_ID));
				}
				case AgentToolNames.SET -> engine.set(values(arguments));
				case AgentToolNames.GET -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY);
					yield engine.get(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY));
				}
				case AgentToolNames.ACTION -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.NAME_KEY, AgentToolNames.CONFIRMED_KEY);
					yield engine.action(AgentTools.requiredString(arguments, AgentToolNames.NAME_KEY),
										AgentTools.optionalBoolean(arguments, AgentToolNames.CONFIRMED_KEY));
				}
				case AgentToolNames.FIND -> find(engine, arguments);
				case AgentToolNames.SAVE -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.CONFIRMED_KEY);
					yield engine.save(AgentTools.optionalBoolean(arguments, AgentToolNames.CONFIRMED_KEY));
				}
				case AgentToolNames.CANCEL -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY);
					yield engine.cancel();
				}
				case AgentToolNames.DELETE -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.CONFIRMED_KEY);
					yield engine.delete(AgentTools.optionalBoolean(arguments, AgentToolNames.CONFIRMED_KEY));
				}
				case AgentToolNames.OBSERVE -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.CHANGES_KEY);
					yield AgentTools.optionalBoolean(arguments, AgentToolNames.CHANGES_KEY) ? engine.observeChanges() : engine.observe();
				}
				case AgentToolNames.ZOOM_IN -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.ROW_KEY);
					yield engine.zoomIn(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY),
										AgentTools.optionalString(arguments, AgentToolNames.ROW_KEY));
				}
				case AgentToolNames.ZOOM_OUT -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY);
					yield engine.zoomOut();
				}
				case AgentToolNames.ADD -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY);
					yield engine.add(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY));
				}
				case AgentToolNames.REMOVE -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.ROW_KEY);
					yield engine.remove(AgentTools.optionalString(arguments, AgentToolNames.BINDING_KEY),
										AgentTools.optionalString(arguments, AgentToolNames.ROW_KEY));
				}
				case AgentToolNames.SELECT -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.ROW_KEY);
					yield engine.select(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY),
										AgentTools.optionalString(arguments, AgentToolNames.ROW_KEY));
				}
				case AgentToolNames.ROWS -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.FILTER_KEY,
														AgentToolNames.SORT_KEY, AgentToolNames.OFFSET_KEY, AgentToolNames.LIMIT_KEY);
					yield engine.rows(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY),
										arguments.get(AgentToolNames.FILTER_KEY),
										arguments.get(AgentToolNames.SORT_KEY),
										AgentTools.integer(arguments, AgentToolNames.OFFSET_KEY, 0, 0, Integer.MAX_VALUE),
										AgentTools.integer(arguments, AgentToolNames.LIMIT_KEY, AgentToolNames.DEFAULT_ROWS_LIMIT, 1, AgentToolNames.MAX_ROWS_LIMIT));
				}
				case AgentToolNames.OK -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.CONFIRMED_KEY);
					yield engine.ok(AgentTools.optionalBoolean(arguments, AgentToolNames.CONFIRMED_KEY));
				}
				case AgentToolNames.ATTACH -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentContent.FILE_NAME_KEY,
														AgentContent.CONTENT_TYPE_KEY, AgentToolNames.BASE64_KEY);
					yield engine.attach(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY),
										AgentTools.requiredString(arguments, AgentContent.FILE_NAME_KEY),
										AgentTools.requiredString(arguments, AgentContent.CONTENT_TYPE_KEY),
										AgentTools.requiredString(arguments, AgentToolNames.BASE64_KEY));
				}
				case AgentToolNames.DOWNLOAD -> {
					AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY);
					yield engine.download(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY));
				}
				default -> throw new IllegalStateException("The conversation tool " + tool + " has no operation");
			};
		}
		catch (RuntimeException e) {
			// refusals, Skyve's exceptions and programming errors as they are
			throw e;
		}
		catch (Exception e) {
			// application code's checked exception
			throw new IllegalStateException("The tool " + tool + " failed", e);
		}
	}

	/**
	 * Opens the record a list grid's zoom or add opens in a new conversation.
	 *
	 * @param engine the engine on the new conversation; never {@code null}
	 * @param opening the record; never {@code null}
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal as {@link ConversationEngine#open(Opening)} refuses
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Map<String, Object> open(@Nonnull ConversationEngine engine, @Nonnull Opening opening) {
		try {
			return engine.open(opening);
		}
		catch (RuntimeException e) {
			// refusals, Skyve's exceptions and programming errors as they are
			throw e;
		}
		catch (Exception e) {
			// application code's checked exception
			throw new IllegalStateException("Opening " + opening.moduleName() + '.' + opening.documentName() + " failed", e);
		}
	}

	/**
	 * Reads the bindings and values of a {@value AgentToolNames#SET}: one {@code binding} with its {@code value} (or a
	 * membership's {@code members}), or an ordered list of them under {@code values}, at most
	 * {@value AgentToolNames#MAX_SET_VALUES}. A binding given with a
	 * {@code grid} and a {@code row} is a data grid's cell: the column's binding in the row of that bizId, which is read
	 * as the element binding {@code <grid>ElementById(<row>).<binding>} ({@link BindUtil#createIdBinding}).
	 *
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the bindings each with its value, in order; never {@code null} or empty
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for arguments that are neither a binding and a value nor
	 * 			a list of them, or a cell without both its grid and its row
	 */
	static @Nonnull List<Map.Entry<String, Object>> values(@Nonnull Map<String, Object> arguments) {
		Object values = arguments.get(AgentToolNames.VALUES_KEY);
		if (values == null) {
			AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.VALUE_KEY,
												AgentToolNames.MEMBERS_KEY, AgentToolNames.GRID_KEY, AgentToolNames.ROW_KEY);
			return List.of(value(arguments));
		}
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.VALUES_KEY);
		if ((! (values instanceof List<?> list)) || list.isEmpty() || (list.size() > AgentToolNames.MAX_SET_VALUES)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
									"The argument values must be a list of 1 to " + AgentToolNames.MAX_SET_VALUES + " bindings and values");
		}
		List<Map.Entry<String, Object>> result = new ArrayList<>(list.size());
		for (Object item : list) {
			if (! (item instanceof Map<?, ?> map)) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Each of values must be an object with a binding and a value");
			}
			Map<String, Object> pair = new LinkedHashMap<>(4);
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				pair.put(String.valueOf(entry.getKey()), entry.getValue());
			}
			AgentTools.refuseOtherArguments(pair, AgentToolNames.BINDING_KEY, AgentToolNames.VALUE_KEY, AgentToolNames.MEMBERS_KEY, AgentToolNames.GRID_KEY,
												AgentToolNames.ROW_KEY);
			result.add(value(pair));
		}
		return result;
	}

	/**
	 * Reads one binding and its value, which must be given, {@code null} to clear, or a membership's members, a list of
	 * at most {@value AgentToolNames#MAX_MEMBERS} bizIds, given instead, which is answered as the value; with a grid and a
	 * row, a data grid's cell, as its element binding.
	 *
	 * @param arguments the arguments or one item of {@code values}; never {@code null}
	 * @return the binding with its value; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the binding is not given, neither or both of the value
	 * 			and the members are given, the members are not a list of bizIds, one of the grid and the row is given
	 * 			without the other, or the row is not a bizId
	 */
	private static @Nonnull Map.Entry<String, Object> value(@Nonnull Map<String, Object> arguments) {
		String binding = AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY);
		boolean value = arguments.containsKey(AgentToolNames.VALUE_KEY);
		if (arguments.containsKey(AgentToolNames.MEMBERS_KEY)) {
			if (value) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Give a value or members, not both");
			}
			return new SimpleImmutableEntry<>(binding, members(arguments.get(AgentToolNames.MEMBERS_KEY)));
		}
		if (! value) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument value is required, null to clear");
		}
		String grid = AgentTools.optionalString(arguments, AgentToolNames.GRID_KEY);
		String row = AgentTools.optionalString(arguments, AgentToolNames.ROW_KEY);
		if ((grid == null) != (row == null)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A cell needs both its grid and its row");
		}
		if ((grid != null) && (row != null)) {
			binding = BindUtil.createIdBinding(grid, rowId(row)) + '.' + binding;
		}
		return new SimpleImmutableEntry<>(binding, arguments.get(AgentToolNames.VALUE_KEY));
	}

	/**
	 * Reads a membership's members: a list of at most {@value AgentToolNames#MAX_MEMBERS} bizIds, by the guard's row-id
	 * rule ({@link ViewGuard#isRowId}).
	 *
	 * @param members the argument; may be {@code null}
	 * @return the bizIds, in order, unmodifiable; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for anything else
	 */
	private static @Nonnull List<String> members(@Nullable Object members) {
		if ((members instanceof List<?> list) && (list.size() <= AgentToolNames.MAX_MEMBERS)) {
			List<String> result = new ArrayList<>(list.size());
			for (Object item : list) {
				if (! ((item instanceof String bizId) && ViewGuard.isRowId(bizId))) {
					throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Each of members must be a bizId");
				}
				result.add(bizId);
			}
			return Collections.unmodifiableList(result);
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument members must be a list of at most " + AgentToolNames.MAX_MEMBERS + " bizIds");
	}

	/**
	 * Checks that a row argument is a bizId as an element binding can hold it, by the guard's one row-id rule
	 * ({@link ViewGuard#isRowId}).
	 *
	 * @param row the row argument; never {@code null}
	 * @return the row; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if it is not
	 */
	static @Nonnull String rowId(@Nonnull String row) {
		if (! ViewGuard.isRowId(row)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A row is a bizId");
		}
		return row;
	}

	/**
	 * Runs a {@value AgentToolNames#FIND}.
	 *
	 * @param engine the engine on the conversation; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the page; never {@code null}
	 * @throws Exception if the lookup's list fails
	 */
	private static @Nonnull Map<String, Object> find(@Nonnull ConversationEngine engine, @Nonnull Map<String, Object> arguments)
	throws Exception {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentToolNames.TEXT_KEY,
											AgentToolNames.START_KEY, AgentToolNames.LIMIT_KEY);
		String text = AgentTools.optionalString(arguments, AgentToolNames.TEXT_KEY);
		if ((text != null) && ((text.length() < AgentToolNames.MIN_SEARCH_TEXT) || (text.length() > AgentToolNames.MAX_SEARCH_TEXT))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
									"The argument text must be " + AgentToolNames.MIN_SEARCH_TEXT + " to " + AgentToolNames.MAX_SEARCH_TEXT + " characters");
		}
		return engine.find(AgentTools.requiredString(arguments, AgentToolNames.BINDING_KEY),
							text,
							AgentTools.integer(arguments, AgentToolNames.START_KEY, 0, 0, Integer.MAX_VALUE),
							AgentTools.integer(arguments, AgentToolNames.LIMIT_KEY, AgentToolNames.DEFAULT_FIND_LIMIT, 1, AgentToolNames.MAX_FIND_LIMIT));
	}

	/**
	 * Runs a tool.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool, which exists and whose scope the principal has; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals
	 * @throws IllegalStateException wrapping a checked exception from reading a list
	 */
	private static @Nonnull Map<String, Object> run(@Nonnull AgentPrincipal principal,
														@Nonnull String tool,
														@Nonnull Map<String, Object> arguments) {
		AgentDiscovery discovery = new AgentDiscovery(principal.user());
		try {
			return switch (tool) {
				case AgentToolNames.DESCRIBE_SYSTEM -> discovery.describeSystem(arguments);
				case AgentToolNames.DESCRIBE_DOCUMENT -> discovery.describeDocument(arguments);
				case AgentToolNames.SEARCH_METADATA -> discovery.searchMetadata(arguments);
				case AgentToolNames.SEARCH_TASKS -> AgentTasks.searchTasks(principal.user(), arguments);
				case AgentToolNames.DESCRIBE_TASK -> AgentTasks.describeTask(principal.user(), arguments);
				default -> new AgentQuery(discovery).query(arguments);
			};
		}
		catch (RuntimeException e) {
			// refusals, security and programming errors as they are
			throw e;
		}
		catch (Exception e) {
			// a list model's checked exception
			throw new IllegalStateException("The tool " + tool + " failed", e);
		}
	}

	/**
	 * Logs a call in one line: at INFO for a result, at WARN for a refusal or an exception. The line names the agent's
	 * token and user ({@link #actor}), and for a task run's call, the run's id and task ({@code taskRun}). A
	 * conversation tool's line names its conversation's key; a read tool's names its module, query and document and, for
	 * a list, the rows it answered.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool's name as called; never {@code null}
	 * @param agentTool the tool the gate found by that name for the principal, or {@code null} if it found none
	 * @param arguments the call's arguments, of which only the module, document and query names and the
	 * 			conversation's key are logged; never {@code null}
	 * @param answer the answer, or {@code null} if the call threw
	 * @param millis the milliseconds the call took
	 */
	private static void log(@Nonnull AgentPrincipal principal,
								@Nonnull String tool,
								@Nullable AgentTool agentTool,
								@Nonnull Map<String, Object> arguments,
								@Nullable AgentAnswer answer,
								long millis) {
		Map<String, Object> result = (answer == null) ? null : answer.result();
		boolean conversation = (agentTool != null) && (agentTool.scope() == AgentScope.write);
		String target = conversation ?
							"in " + conversationKey(arguments, result) :
							"on " + name(arguments, AgentToolNames.MODULE_KEY) + '.' + name(arguments, AgentToolNames.QUERY_KEY) + '/' + name(arguments, AgentToolNames.DOCUMENT_KEY);
		String key = OWASP.sanitiseLog(principal.key());
		String user = actor(principal);
		String toolName = loggable(tool);
		Long elapsed = Long.valueOf(millis);
		if (answer == null) {
			LOGGER.warn("Agent call {} by {} as {} {} failed in {} ms", toolName, key, user, target, elapsed);
			return;
		}
		String code = answer.code();
		if (code != null) {
			LOGGER.warn("Agent call {} by {} as {} {} refused {} in {} ms", toolName, key, user, target, code, elapsed);
			return;
		}
		Object rows = (result == null) ? null : result.get(AgentToolNames.ROWS_KEY);
		if ((! conversation) && (rows instanceof List<?> rowList)) {
			LOGGER.info("Agent call {} by {} as {} {} answered {} rows in {} ms", toolName, key, user, target, Integer.valueOf(rowList.size()), elapsed);
		}
		else {
			LOGGER.info("Agent call {} by {} as {} {} answered in {} ms", toolName, key, user, target, elapsed);
		}
	}

	/**
	 * Returns who makes a call, as its log line names them: the user's name, and for a call of a task run, the run's
	 * {@code taskRun} (its id, then the task's key), so that the log ties each step to its run.
	 *
	 * @param principal the agent; never {@code null}
	 * @return the user, then {@code in task run <taskRun>} for a run's call, each sanitised for the log; never
	 * 			{@code null}
	 */
	static @Nonnull String actor(@Nonnull AgentPrincipal principal) {
		String result = String.valueOf(OWASP.sanitiseLog(principal.user().getName()));
		String taskRun = principal.taskRun();
		return (taskRun == null) ? result : result + " in task run " + OWASP.sanitiseLog(taskRun);
	}

	/**
	 * Returns the key of the conversation a call worked on, as it can be logged: the conversation it named, else the
	 * one its result names (an {@value AgentToolNames#OPEN}), never the bizId that follows the key in a web id.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the call's result, or {@code null} for none
	 * @return the key, or {@code -} for none; never {@code null}
	 */
	static @Nonnull String conversationKey(@Nonnull Map<String, Object> arguments, @Nullable Map<String, Object> result) {
		Object webId = arguments.get(AgentToolNames.CONVERSATION_KEY);
		if ((! (webId instanceof String)) && (result != null)) {
			webId = result.get(AgentToolNames.CONVERSATION_KEY);
		}
		if (webId instanceof String string) {
			return loggable((string.length() > AgentConversations.KEY_LENGTH) ? string.substring(0, AgentConversations.KEY_LENGTH) : string);
		}
		return "-";
	}

	/**
	 * Returns a name argument as it can be logged.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @return the argument as {@link #loggable(String)} makes it, or {@code -} if it is not a string; never
	 * 			{@code null}
	 */
	static @Nonnull String name(@Nonnull Map<String, Object> arguments, @Nonnull String name) {
		Object value = arguments.get(name);
		return (value instanceof String string) ? loggable(string) : "-";
	}

	/**
	 * Returns a name an agent sent as it can be logged: at most {@value #MAX_LOGGED_NAME} characters, then
	 * {@code ...}, with control characters replaced, so that a call cannot flood or forge the log.
	 *
	 * @param name the name; never {@code null}
	 * @return the loggable name; never {@code null}
	 */
	private static @Nonnull String loggable(@Nonnull String name) {
		String bounded = (name.length() > MAX_LOGGED_NAME) ? name.substring(0, MAX_LOGGED_NAME) + "..." : name;
		String result = OWASP.sanitiseLog(bounded);
		return (result == null) ? "-" : result;
	}
}
