package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.TaskFailures.CallRefusedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A task run's engine calls: each through {@link AgentService#call} as the run's principal (the caller's, carrying the
 * run's {@code taskRun}), in-process on the caller's persistence as {@code InProcessAgentEndpoint} calls (the
 * transaction rolled back and begun again after each call, and the caller's persistence the thread's again whatever
 * the call did), with its arguments made a JSON round trip first, as a transport reads them, and within the run's
 * budget ({@code agent.task}): steps, seconds, steps a minute for the user, and open conversations.
 *
 * <p>The caller follows the conversations the run opens: each by its key, with the web id ({@code c}) of its latest
 * answer and its latest observation (or none when a call answered a {@code c} with no observation, such as an
 * {@value AgentToolNames#OK} back to the record below). {@link #cancelOpen()} ends every one still open, as nothing
 * resumes a run in 3a.
 *
 * <p>Threading: one per run, on the run's thread.
 */
final class TaskCaller {
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_STEPS = "maxSteps";
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_ITERATIONS = "maxIterations";
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_SECONDS = "maxSeconds";
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_DEPTH = "maxDepth";
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_OPEN_CONVERSATIONS = "maxOpenConversations";
	/** The setting {@value} under {@code agent.task}. */
	static final String STEPS_PER_MINUTE = "stepsPerMinute";
	/** The most cancels that end one conversation, each going back to the record below, so that a loop ends. */
	private static final int MAX_CANCELS = 100;

	/** The engine calls each user's task runs make a minute on this node. */
	private static final FixedWindowCounter STEP_COUNTER = new FixedWindowCounter("Agent task steps", Integer.MAX_VALUE);

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(TaskCaller.class);

	/**
	 * A run's budget, as {@code skyve.json}'s {@code agent.task} set it when the run started.
	 *
	 * @param maxSteps the most engine calls
	 * @param maxIterations the most iterations of one {@code forEach}
	 * @param maxSeconds the most seconds the run takes
	 * @param maxDepth the most nested {@code call}s
	 * @param maxOpenConversations the most conversations open at once
	 * @param stepsPerMinute the most engine calls a minute for the user, over every run
	 */
	record Budget(int maxSteps, int maxIterations, int maxSeconds, int maxDepth, int maxOpenConversations, int stepsPerMinute) {
		/**
		 * Returns the budget the settings give now.
		 *
		 * @return the budget; never {@code null}
		 */
		static @Nonnull Budget current() {
			return new Budget(UtilImpl.AGENT_TASK_MAX_STEPS,
								UtilImpl.AGENT_TASK_MAX_ITERATIONS,
								UtilImpl.AGENT_TASK_MAX_SECONDS,
								UtilImpl.AGENT_TASK_MAX_DEPTH,
								UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS,
								UtilImpl.AGENT_TASK_STEPS_PER_MINUTE);
		}
	}

	/** The principal every call is made as: the caller's, with the run's {@code taskRun}. */
	private final @Nonnull AgentPrincipal principal;
	/** The caller's persistence, the thread's when the run started. */
	private final @Nonnull AbstractPersistence persistence;
	/** The run's budget. */
	private final @Nonnull Budget budget;
	/** When the run must have ended, in epoch milliseconds. */
	private final long deadline;
	/** The key the user's steps a minute are counted under. */
	private final @Nonnull String userKey;
	/** The engine calls made so far. */
	private int steps = 0;
	/** The conversations open, by key, each with the web id of its latest answer, in the order they were opened. */
	private final Map<String, String> open = new LinkedHashMap<>();
	/** The latest observation of each open conversation, or no entry when it must be observed again. */
	private final Map<String, Map<String, Object>> observations = new HashMap<>();

	/**
	 * Creates the caller of a run.
	 *
	 * @param principal the run's principal, carrying its {@code taskRun}; never {@code null}
	 * @param budget the run's budget; never {@code null}
	 * @param started when the run started, in epoch milliseconds
	 */
	TaskCaller(@Nonnull AgentPrincipal principal, @Nonnull Budget budget, long started) {
		this.principal = principal;
		this.budget = budget;
		persistence = AbstractPersistence.get();
		deadline = started + (budget.maxSeconds() * 1000L);
		User user = principal.user();
		userKey = user.getCustomerName() + '/' + user.getId();
	}

	/**
	 * Returns the run's principal.
	 *
	 * @return the principal; never {@code null}
	 */
	@Nonnull AgentPrincipal getPrincipal() {
		return principal;
	}

	/**
	 * Returns the run's budget.
	 *
	 * @return the budget; never {@code null}
	 */
	@Nonnull Budget getBudget() {
		return budget;
	}

	/**
	 * Fails the run if it has taken longer than its budget allows.
	 *
	 * @throws LimitReachedException {@value #MAX_SECONDS} if it has
	 */
	void checkTime() {
		if (System.currentTimeMillis() > deadline) {
			throw new LimitReachedException(MAX_SECONDS,
											budget.maxSeconds(),
											"The run took more than " + budget.maxSeconds() + " seconds");
		}
	}

	/**
	 * Makes one engine call, within the budget.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the tool's arguments, as values JSON writes; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws LimitReachedException if the call would go over the budget, or opened a conversation over it (which is
	 * 			then open, for {@link #cancelOpen()} to end)
	 * @throws CallRefusedException for a refusal, with its detail less any confirmation or question id, or for a call
	 * 			that threw ({@value DefaultTaskRunner#EXCEPTION_CODE})
	 */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		checkTime();
		if (steps >= budget.maxSteps()) {
			throw new LimitReachedException(MAX_STEPS, budget.maxSteps(), "The run made more than " + budget.maxSteps() + " engine calls");
		}
		if (AgentToolNames.OPEN.equals(tool) && (open.size() >= budget.maxOpenConversations())) {
			throw tooManyConversations();
		}
		int retryAfterSeconds = STEP_COUNTER.count(userKey, budget.stepsPerMinute(), System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			throw new LimitReachedException(STEPS_PER_MINUTE,
											budget.stepsPerMinute(),
											"The user's task runs made more than " + budget.stepsPerMinute() +
												" engine calls a minute; try again in " + retryAfterSeconds + " seconds");
		}
		steps++;
		Map<String, Object> wire = json(arguments);
		AgentAnswer answer = invoke(tool, wire);
		String code = answer.code();
		if (code != null) {
			throw new CallRefusedException(code, Objects.requireNonNull(answer.message()), withoutIds(answer.detail()));
		}
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		follow(tool, wire, result);
		if (result.containsKey(AgentToolNames.OPENED_FROM_KEY) && (open.size() > budget.maxOpenConversations())) {
			throw tooManyConversations();
		}
		return result;
	}

	/**
	 * Returns the limit of open conversations reached.
	 *
	 * @return the exception to throw; never {@code null}
	 */
	private @Nonnull LimitReachedException tooManyConversations() {
		return new LimitReachedException(MAX_OPEN_CONVERSATIONS,
											budget.maxOpenConversations(),
											"The run would have more than " + budget.maxOpenConversations() + " conversations open");
	}

	/**
	 * Calls the agent service as the run's principal on the caller's persistence, then makes the caller's persistence
	 * the thread's again, rolls its transaction back and begins another, as {@code InProcessAgentEndpoint} does.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the arguments, as JSON reads them; never {@code null}
	 * @return the answer; never {@code null}
	 * @throws CallRefusedException {@value DefaultTaskRunner#EXCEPTION_CODE} for a call that threw, logged at WARN
	 */
	private @Nonnull AgentAnswer invoke(@Nonnull String tool, @Nonnull Map<String, Object> wire) {
		AgentService service = EXT.getAgentService();
		try {
			return service.call(principal, tool, wire);
		}
		catch (RuntimeException e) {
			LOGGER.warn("Agent task run {} call {} failed", OWASP.sanitiseLog(principal.taskRun()), tool, e);
			throw new CallRefusedException(DefaultTaskRunner.EXCEPTION_CODE,
											"The call " + tool + " failed with " + e.getClass().getName(),
											null);
		}
		finally {
			restore();
		}
	}

	/**
	 * Makes the caller's persistence the thread's again, rolls its transaction back and begins another.
	 */
	private void restore() {
		if (AbstractPersistence.get() != persistence) {
			persistence.setForThread();
		}
		persistence.rollback();
		persistence.begin();
	}

	/**
	 * Follows the conversations a call answered: one it opened or moved to, by its new web id and observation; one
	 * that went back to the record below, by its web id with no observation; and one that ended.
	 *
	 * @param tool the tool called; never {@code null}
	 * @param wire the call's arguments; never {@code null}
	 * @param result the call's result; never {@code null}
	 */
	private void follow(@Nonnull String tool, @Nonnull Map<String, Object> wire, @Nonnull Map<String, Object> result) {
		Object resultWebId = result.get(AgentToolNames.CONVERSATION_KEY);
		if (resultWebId instanceof String webId) {
			String key = AgentConversations.key(webId);
			open.put(key, webId);
			if (result.containsKey(AgentToolNames.FIELDS_KEY)) {
				observations.put(key, result);
			}
			else {
				observations.remove(key);
			}
		}
		else if (ends(tool) && (wire.get(AgentToolNames.CONVERSATION_KEY) instanceof String webId)) {
			String key = AgentConversations.key(webId);
			open.remove(key);
			observations.remove(key);
			// the record below may show what the ended conversation changed
			observations.clear();
		}
	}

	/**
	 * Indicates whether a tool ends its conversation, unless it answers the web id of the record below.
	 *
	 * @param tool the tool; never {@code null}
	 * @return {@code true} for {@value AgentToolNames#OK}, {@value AgentToolNames#CANCEL} and
	 * 			{@value AgentToolNames#DELETE}
	 */
	static boolean ends(@Nonnull String tool) {
		return AgentToolNames.OK.equals(tool) || AgentToolNames.CANCEL.equals(tool) || AgentToolNames.DELETE.equals(tool);
	}

	/**
	 * Returns the web id of an open conversation's latest answer.
	 *
	 * @param key the conversation's key; never {@code null}
	 * @return the web id, or {@code null} if the conversation is not open
	 */
	@Nullable String webId(@Nonnull String key) {
		return open.get(key);
	}

	/**
	 * Returns an open conversation's latest observation.
	 *
	 * @param key the conversation's key; never {@code null}
	 * @return the observation, or {@code null} if it must be observed again, or is not open
	 */
	@Nullable Map<String, Object> observation(@Nonnull String key) {
		return observations.get(key);
	}

	/**
	 * Indicates whether a conversation is open.
	 *
	 * @param key the conversation's key; never {@code null}
	 * @return {@code true} if it is
	 */
	boolean isOpen(@Nonnull String key) {
		return open.containsKey(key);
	}

	/**
	 * Ends every conversation the run opened that is still open, the latest first, with
	 * {@value AgentToolNames#CANCEL} (again for each record below that a cancel goes back to), outside the budget. A
	 * refusal or failure is logged and the next conversation cancelled: a conversation not ended is forgotten when it
	 * expires.
	 */
	void cancelOpen() {
		List<String> keys = new ArrayList<>(open.keySet());
		for (int i = keys.size() - 1; i >= 0; i--) {
			String key = keys.get(i);
			String webId = open.get(key);
			int cancels = 0;
			while ((webId != null) && (cancels < MAX_CANCELS)) {
				cancels++;
				webId = cancel(webId);
			}
			open.remove(key);
			observations.remove(key);
		}
	}

	/**
	 * Cancels a conversation once.
	 *
	 * @param webId the conversation's web id; never {@code null}
	 * @return the web id of the record below that the cancel went back to, or {@code null} once the conversation
	 * 			ended or the cancel was refused or failed
	 */
	private @Nullable String cancel(@Nonnull String webId) {
		Map<String, Object> arguments = new LinkedHashMap<>(2);
		arguments.put(AgentToolNames.CONVERSATION_KEY, webId);
		try {
			AgentAnswer answer = EXT.getAgentService().call(principal, AgentToolNames.CANCEL, arguments);
			Map<String, Object> result = answer.result();
			if (result == null) {
				if (LOGGER.isWarnEnabled()) {
					LOGGER.warn("Agent task run {} could not cancel a conversation: {}", OWASP.sanitiseLog(principal.taskRun()), answer.code());
				}
				return null;
			}
			return (result.get(AgentToolNames.CONVERSATION_KEY) instanceof String below) ? below : null;
		}
		catch (RuntimeException e) {
			LOGGER.warn("Agent task run {} could not cancel a conversation", OWASP.sanitiseLog(principal.taskRun()), e);
			return null;
		}
		finally {
			restore();
		}
	}

	/**
	 * Makes a JSON round trip of arguments, as an MCP transport writes and reads them, so that the engine sees only
	 * strings, {@link Long}s, {@link java.math.BigDecimal}s, booleans, lists and maps.
	 *
	 * @param arguments the arguments; never {@code null}
	 * @return the arguments as JSON reads them; never {@code null}
	 * @throws IllegalStateException if they cannot be written or read
	 */
	static @Nonnull Map<String, Object> json(@Nonnull Map<String, Object> arguments) {
		try {
			return Objects.requireNonNull(JSON.unmarshall(JSON.marshall(arguments), Map.class));
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not make a JSON round trip of " + arguments.keySet(), e);
		}
	}

	/**
	 * Returns a refusal's detail without the id of a question (a confirmation's id is never in a detail), so that no
	 * transport can ask a person for a question a run has already let go.
	 *
	 * @param detail the detail, or {@code null}
	 * @return a copy without the id, or {@code null} for none
	 */
	static @Nullable Map<String, Object> withoutIds(@Nullable Map<String, Object> detail) {
		if (detail == null) {
			return null;
		}
		Map<String, Object> result = new LinkedHashMap<>(detail);
		if (result.get(AgentRefusal.PENDING_QUESTION_KEY) instanceof Map<?, ?> question) {
			Map<String, Object> copy = new LinkedHashMap<>();
			for (Map.Entry<?, ?> entry : question.entrySet()) {
				copy.put(String.valueOf(entry.getKey()), entry.getValue());
			}
			copy.remove(AgentToolNames.ID_KEY);
			result.put(AgentRefusal.PENDING_QUESTION_KEY, copy);
		}
		return result;
	}
}
