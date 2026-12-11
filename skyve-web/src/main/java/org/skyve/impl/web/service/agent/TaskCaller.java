package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.domain.Bean;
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
 * budget ({@code agent.task}): steps, statements, seconds, steps a minute for the user, and open conversations, both
 * the run's own and the principal's, so that a run never makes the agent's token forget a conversation. A limit once
 * reached stays reached: every later call is refused with it, and {@link #checkReached()} throws it again, so that a
 * Java task cannot carry on past one by catching it.
 *
 * <p>The caller follows the conversations the run opens: each by its key, with the web id ({@code c}) of its latest
 * answer and its latest observation (or none when a call answered a {@code c} with no observation, such as an
 * {@value AgentToolNames#OK} back to the record below). {@link #cancelOpen()} ends every one still open, as nothing
 * resumes a run, and {@link #cancelOpenedSince} those a called task left open. It also records the records every
 * {@value AgentToolNames#OK} and {@value AgentToolNames#SAVE} saved ({@link #getSaved()}), whether a file task's
 * statement or a Java task made the call.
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
	/** The setting {@value} under {@code agent.task}. */
	static final String MAX_STATEMENTS = "maxStatements";
	/** The most cancels that end one conversation, each going back to the record below, so that a loop ends. */
	private static final int MAX_CANCELS = 100;

	/**
	 * The engine calls each user's task runs make a minute on this node. It is global, not per run, because
	 * {@value #STEPS_PER_MINUTE} bounds a user's runs together (many short runs as much as one long one). Its windows
	 * are fixed minutes, so a user can make up to twice the setting across a minute's boundary.
	 */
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
	 * @param maxStatements the most statements the run executes, its calls' and loops' included
	 */
	record Budget(int maxSteps,
					int maxIterations,
					int maxSeconds,
					int maxDepth,
					int maxOpenConversations,
					int stepsPerMinute,
					int maxStatements) {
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
								UtilImpl.AGENT_TASK_STEPS_PER_MINUTE,
								UtilImpl.AGENT_TASK_MAX_STATEMENTS);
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
	/** The statements executed so far. */
	private int statements = 0;
	/** The limit the run reached, which every later call is refused with, or {@code null} for none yet. */
	private @Nullable LimitReachedException reached = null;
	/** The conversations open, by key, each with the web id of its latest answer, in the order they were opened. */
	private final Map<String, String> open = new LinkedHashMap<>();
	/** The latest observation of each open conversation, or no entry when it must be observed again. */
	private final Map<String, Map<String, Object>> observations = new HashMap<>();
	/** The records saved, each its module, document and bizId, in the order first saved. */
	private final Set<List<String>> saved = new LinkedHashSet<>();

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
			throw reach(new LimitReachedException(MAX_SECONDS,
													budget.maxSeconds(),
													"The run took more than " + budget.maxSeconds() + " seconds"));
		}
	}

	/**
	 * Counts a statement about to be executed, before it runs: fails the run if it has taken longer than its budget
	 * allows, or would execute more statements than it allows, so that a loop that makes no engine call still ends.
	 *
	 * @throws LimitReachedException {@value #MAX_SECONDS} or {@value #MAX_STATEMENTS} if it has, or the limit the run
	 * 			reached already
	 */
	void statement() {
		checkReached();
		checkTime();
		if (statements >= budget.maxStatements()) {
			throw reach(new LimitReachedException(MAX_STATEMENTS,
													budget.maxStatements(),
													"The run executed more than " + budget.maxStatements() + " statements"));
		}
		statements++;
	}

	/**
	 * Fails the run again with the limit it reached, if any: a Java task that caught it still ends the run there.
	 *
	 * @throws LimitReachedException the limit the run reached, if it reached one
	 */
	void checkReached() {
		LimitReachedException limit = reached;
		if (limit != null) {
			throw limit;
		}
	}

	/**
	 * Remembers the first limit the run reaches, so that every later call is refused with it.
	 *
	 * @param limit the limit reached; never {@code null}
	 * @return the limit, to throw; never {@code null}
	 */
	@Nonnull LimitReachedException reach(@Nonnull LimitReachedException limit) {
		if (reached == null) {
			reached = limit;
		}
		return limit;
	}

	/**
	 * Makes one engine call, within the budget, and records what an {@value AgentToolNames#OK} or
	 * {@value AgentToolNames#SAVE} saved; an {@value AgentToolNames#OK} on a conversation with no observation since it
	 * changed observes it first, as another engine call, for the saved record's document.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the tool's arguments, as values JSON writes; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws LimitReachedException if the run reached a limit already, the call would go over the budget (or open a
	 * 			conversation that would make the principal keep more than {@link AgentConversations#MAX_PER_PRINCIPAL}),
	 * 			or it opened a conversation over the budget (which is then open, for {@link #cancelOpen()} to end)
	 * @throws CallRefusedException for a refusal, with its detail less any confirmation or question id, or for a call
	 * 			that threw ({@value DefaultTaskRunner#EXCEPTION_CODE})
	 */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		Map<String, Object> wire = json(arguments);
		// an OK answers no observation of what it saved: the record's is the one before it, observed first if need be
		Map<String, Object> before = AgentToolNames.OK.equals(tool) ? before(wire) : null;
		checkReached();
		checkTime();
		if (steps >= budget.maxSteps()) {
			throw reach(new LimitReachedException(MAX_STEPS, budget.maxSteps(), "The run made more than " + budget.maxSteps() + " engine calls"));
		}
		if (AgentToolNames.OPEN.equals(tool) && (open.size() >= budget.maxOpenConversations())) {
			throw reach(tooManyConversations());
		}
		if (mayOpen(tool) && (AgentConversations.count(principal.key()) >= AgentConversations.MAX_PER_PRINCIPAL)) {
			throw reach(new LimitReachedException(MAX_OPEN_CONVERSATIONS,
													AgentConversations.MAX_PER_PRINCIPAL,
													"The agent has " + AgentConversations.MAX_PER_PRINCIPAL +
														" conversations open, the most it keeps: another would make it forget its oldest"));
		}
		int retryAfterSeconds = STEP_COUNTER.count(userKey, budget.stepsPerMinute(), System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			throw reach(new LimitReachedException(STEPS_PER_MINUTE,
													budget.stepsPerMinute(),
													"The user's task runs made more than " + budget.stepsPerMinute() +
														" engine calls a minute; try again in " + retryAfterSeconds + " seconds"));
		}
		steps++;
		AgentAnswer answer = invoke(tool, wire);
		String code = answer.code();
		if (code != null) {
			throw new CallRefusedException(code, Objects.requireNonNull(answer.message()), withoutIds(answer.detail()));
		}
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		if (before != null) {
			addSaved(before, result.get(Bean.DOCUMENT_ID));
		}
		else if (AgentToolNames.SAVE.equals(tool)) {
			addSaved(result, result.get(Bean.DOCUMENT_ID));
		}
		follow(tool, wire, result);
		if (result.containsKey(AgentToolNames.OPENED_FROM_KEY) && (open.size() > budget.maxOpenConversations())) {
			throw reach(tooManyConversations());
		}
		return result;
	}

	/**
	 * Returns the latest observation of the conversation an {@value AgentToolNames#OK} names, observing it first (one
	 * engine call of the run) when no call answered one since it changed, so that what it saves can be recorded.
	 *
	 * @param wire the {@value AgentToolNames#OK}'s arguments; never {@code null}
	 * @return the observation, or {@code null} when the arguments name no conversation the run has open (the call
	 * 			then refuses itself)
	 * @throws LimitReachedException as {@link #call} does for the observation
	 * @throws CallRefusedException as {@link #call} does for the observation
	 */
	private @Nullable Map<String, Object> before(@Nonnull Map<String, Object> wire) {
		// a web id too short to name a conversation's bean names none
		if ((! (wire.get(AgentToolNames.CONVERSATION_KEY) instanceof String webId)) || (webId.length() <= AgentConversations.KEY_LENGTH)) {
			return null;
		}
		String key = AgentConversations.key(webId);
		if (! open.containsKey(key)) {
			return null;
		}
		Map<String, Object> result = observations.get(key);
		if (result == null) {
			Map<String, Object> arguments = new LinkedHashMap<>(2);
			arguments.put(AgentToolNames.CONVERSATION_KEY, webId);
			result = call(AgentToolNames.OBSERVE, arguments);
		}
		return result;
	}

	/**
	 * Records a record saved.
	 *
	 * @param observation an observation of the record, naming its module and document; never {@code null}
	 * @param bizId the record's bizId, or {@code null} for none
	 */
	private void addSaved(@Nonnull Map<String, Object> observation, @Nullable Object bizId) {
		if (bizId instanceof String id) {
			// every observation names its module and document
			saved.add(List.of((String) observation.get(AgentToolNames.MODULE_KEY), (String) observation.get(AgentToolNames.DOCUMENT_KEY), id));
		}
	}

	/**
	 * Returns the records the run saved, its file tasks' and its Java tasks' alike. A record saved and then deleted
	 * stays listed: it was saved at some point of the run.
	 *
	 * @return each its module, document and bizId, in the order first saved; never {@code null}
	 */
	@Nonnull List<Map<String, Object>> getSaved() {
		List<Map<String, Object>> result = new ArrayList<>(saved.size());
		for (List<String> key : saved) {
			Map<String, Object> entry = new LinkedHashMap<>(4);
			entry.put(AgentToolNames.MODULE_KEY, key.get(0));
			entry.put(AgentToolNames.DOCUMENT_KEY, key.get(1));
			entry.put(Bean.DOCUMENT_ID, key.get(2));
			result.add(entry);
		}
		return result;
	}

	/**
	 * Indicates whether a tool can open a conversation: {@value AgentToolNames#OPEN}, and a list grid's
	 * {@value AgentToolNames#ADD} or {@value AgentToolNames#ZOOM_IN}, which open the row's record in a new one.
	 *
	 * @param tool the tool; never {@code null}
	 * @return {@code true} if it can
	 */
	private static boolean mayOpen(@Nonnull String tool) {
		return AgentToolNames.OPEN.equals(tool) || AgentToolNames.ADD.equals(tool) || AgentToolNames.ZOOM_IN.equals(tool);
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
			observations.remove(key);
			if (result.containsKey(AgentToolNames.FIELDS_KEY)) {
				observations.put(key, result);
			}
		}
		else if (ends(tool) && (wire.get(AgentToolNames.CONVERSATION_KEY) instanceof String webId)) {
			open.remove(AgentConversations.key(webId));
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
		cancelAll(new ArrayList<>(open.keySet()));
	}

	/**
	 * Returns the keys of the conversations open now, for {@link #cancelOpenedSince} once a called task returns.
	 *
	 * @return a copy of the keys; never {@code null}
	 */
	@Nonnull Set<String> openKeys() {
		return new LinkedHashSet<>(open.keySet());
	}

	/**
	 * Ends every conversation still open that was not open before, as {@link #cancelOpen()} does, so that a called task
	 * leaves its caller's record current: what it saved stays saved, as a cancel ends only the conversation.
	 *
	 * @param before the keys that were open before ({@link #openKeys()}); never {@code null}
	 */
	void cancelOpenedSince(@Nonnull Set<String> before) {
		List<String> keys = new ArrayList<>(open.size());
		for (String key : open.keySet()) {
			if (! before.contains(key)) {
				keys.add(key);
			}
		}
		cancelAll(keys);
	}

	/**
	 * Ends open conversations, the last of the list first, each with {@value AgentToolNames#CANCEL} (again for each
	 * record below that a cancel goes back to), outside the budget.
	 *
	 * @param keys the conversations' keys, in the order they were opened; never {@code null}
	 */
	private void cancelAll(@Nonnull List<String> keys) {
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
