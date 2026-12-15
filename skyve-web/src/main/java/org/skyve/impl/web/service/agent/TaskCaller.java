package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.domain.Bean;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.agent.AgentConfirmation;
import org.skyve.impl.web.service.agent.TaskFailures.CallRefusedException;
import org.skyve.impl.web.service.agent.TaskFailures.CallWaitsException;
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
 * <p>A statement's call ({@link #step}) can wait: a hold for the person's confirmation or a question of application
 * code is thrown as a {@link CallWaitsException}, for the run to wait under its own id; a Java task's call
 * ({@link #call}) is refused for either, as before. Once the person has confirmed the run ({@link #confirmed}), a
 * statement's call whose view asks a confirmation text the person was shown is made again with {@code confirmed}, and
 * a hold whose operations are within what the person was shown is confirmed in-process, each use counted down; any
 * other hold, a delete always, waits for the person. A resumed run's next call of the waiting tool carries the
 * person's confirmation or answer ({@link #reply}). A run that waits keeps its caller, which is bound again to the
 * resuming request's principal and persistence ({@link #resume}); its seconds count the run's working time only.
 *
 * <p>The caller follows the conversations the run opens: each by its key, with the web id ({@code c}) of its latest
 * answer and its latest observation (or none when a call answered a {@code c} with no observation, such as an
 * {@value AgentToolNames#OK} back to the record below). {@link #cancelOpen()} ends every one still open when the run
 * ends (finished, failed, discarded or expired), and {@link #cancelOpenedSince} those a called task left open; a run
 * that waits keeps them open. It also records the records every
 * {@value AgentToolNames#OK} and {@value AgentToolNames#SAVE} saved ({@link #getSaved()}), whether a file task's
 * statement or a Java task made the call.
 *
 * <p>Threading: one per run, used by one request at a time: the run's, then each request that resumes it, which the
 * run store's busy flag keeps apart ({@link TaskRuns}).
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
	 * The most times one statement's call is made again in-process (with {@code confirmed}, or confirmed by the run's
	 * confirmation), so that an engine that held it each time cannot loop the run.
	 */
	private static final int MAX_SETTLES = 10;
	/** The inner code {@value}: the person declined the question a statement's call asked. */
	static final String DECLINED = "declined";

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

	/**
	 * A confirmation or answer the next call of its tool carries: the person's confirmation of a hold, or the answer to
	 * a question application code asked, by the engine's id, with the arguments of the call it was asked for, which the
	 * engine bound it to.
	 *
	 * @param id the engine's confirmation or question id; never {@code null}
	 * @param tool the tool of the call it is for; never {@code null}
	 * @param question {@code true} for an answer, {@code false} for a confirmation
	 * @param code the chosen button's code, or {@code null} for a confirmation or a decline
	 * @param wire the arguments of the call it is for, as that call made them; never {@code null}
	 */
	record Reply(@Nonnull String id, @Nonnull String tool, boolean question, @Nullable String code, @Nonnull Map<String, Object> wire) {
		/**
		 * Returns the reply as text without its id, so that logging or printing it never shows the id.
		 *
		 * @return the tool, whether it answers a question, and its code; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "Reply[tool=" + tool + ", question=" + question + ", code=" + code + ']';
		}
	}

	/**
	 * What the person confirmed for a run ({@code confirm="human"}): how many more times each action tagged
	 * {@code human} may run without asking again, by its operation key ({@code null} for as many as the run reaches),
	 * and the view confirmation texts they were shown. A delete is never within it.
	 */
	static final class Scope {
		/** The runs left of each operation, by key; a {@code null} value for any number. */
		private final @Nonnull Map<String, Integer> left;
		/** The confirmation texts the person was shown. */
		private final @Nonnull Set<String> texts;

		/**
		 * Creates what the person confirmed.
		 *
		 * @param operations each action's runs, by operation key, {@code null} for any number; never {@code null}
		 * @param texts the confirmation texts shown; never {@code null}
		 */
		Scope(@Nonnull Map<String, Integer> operations, @Nonnull Set<String> texts) {
			left = new HashMap<>(operations);
			this.texts = Set.copyOf(texts);
		}

		/**
		 * Indicates whether a hold's operations are within what is left: each key shown, never a delete, and its runs
		 * no more than are left.
		 *
		 * @param operations the hold's operations, by key, each with its runs; never {@code null}
		 * @return {@code true} if they are
		 */
		boolean covers(@Nonnull Map<String, Integer> operations) {
			if (operations.isEmpty()) {
				return false;
			}
			for (Map.Entry<String, Integer> operation : operations.entrySet()) {
				String key = operation.getKey();
				if (ConversationEngine.DELETE_ACTION.equals(key) || (! left.containsKey(key))) {
					return false;
				}
				Integer runs = left.get(key);
				if ((runs != null) && (runs.intValue() < operation.getValue().intValue())) {
					return false;
				}
			}
			return true;
		}

		/**
		 * Counts down a hold's operations, once the run confirmed it.
		 *
		 * @param operations the hold's operations, within what is left; never {@code null}
		 */
		void use(@Nonnull Map<String, Integer> operations) {
			for (Map.Entry<String, Integer> operation : operations.entrySet()) {
				int used = operation.getValue().intValue();
				// a null count is any number, which stays so
				left.computeIfPresent(operation.getKey(), (key, runs) -> Integer.valueOf(runs.intValue() - used));
			}
		}

		/**
		 * Indicates whether the person was shown a confirmation text.
		 *
		 * @param text the text, as plain text; never {@code null}
		 * @return {@code true} if they were
		 */
		boolean shows(@Nonnull String text) {
			return texts.contains(text);
		}
	}

	/** The principal every call is made as: the caller's, with the run's {@code taskRun}; the resuming request's. */
	private @Nonnull AgentPrincipal principal;
	/** The caller's persistence, the thread's when the run started or was last resumed. */
	private @Nonnull AbstractPersistence persistence;
	/** The run's budget. */
	private final @Nonnull Budget budget;
	/** When the run must have ended, in epoch milliseconds: its seconds less the working time of earlier requests. */
	private long deadline;
	/** The working time of the run's earlier requests, in milliseconds: a wait is not counted. */
	private long usedMillis = 0;
	/** When this request's work on the run started, in epoch milliseconds. */
	private long resumed;
	/** How many conversations the run has open, read by the run store across runs. */
	private final AtomicInteger openCount = new AtomicInteger();
	/** How many places among the key's run conversations the run's calls hold ({@link TaskRuns#reserve}). */
	private final AtomicInteger reserved = new AtomicInteger();
	/** The confirmation or answer the next call of its tool carries, or {@code null} for none. */
	private @Nullable Reply reply = null;
	/** What the person confirmed for the run, or {@code null} before they confirmed it (or for a run never confirmed). */
	private @Nullable Scope scope = null;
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
		resumed = started;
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
	 * Binds a waiting run's caller to the request that resumes it: its principal (the caller's, with the run's
	 * {@code taskRun}) and the thread's persistence, a deadline of the run's seconds less its earlier working time, and
	 * no observation kept, as the caller may have changed the run's conversations while it waited.
	 *
	 * @param resuming the resuming request's principal, with the run's {@code taskRun}; never {@code null}
	 * @param now when the request's work on the run starts, in epoch milliseconds
	 */
	void resume(@Nonnull AgentPrincipal resuming, long now) {
		principal = resuming;
		persistence = AbstractPersistence.get();
		resumed = now;
		deadline = now + (budget.maxSeconds() * 1000L) - usedMillis;
		observations.clear();
	}

	/**
	 * Counts this request's working time when the run stops to wait, so that the wait is not counted.
	 *
	 * @param now when the run stops, in epoch milliseconds
	 */
	void pause(long now) {
		usedMillis += now - resumed;
	}

	/**
	 * Sets the confirmation or answer the next call of its tool carries, as a resumed run makes the call that waited
	 * again.
	 *
	 * @param next the reply; never {@code null}
	 */
	void reply(@Nonnull Reply next) {
		reply = next;
	}

	/**
	 * Records what the person confirmed for the run, for the calls after it.
	 *
	 * @param confirmed what they confirmed; never {@code null}
	 */
	void confirmed(@Nonnull Scope confirmed) {
		scope = confirmed;
	}

	/**
	 * Returns how many conversations the run has open, for the run store's count across runs; read from any thread.
	 *
	 * @return the count
	 */
	int openCount() {
		return openCount.get();
	}

	/**
	 * Returns how many places among the key's run conversations the run's calls hold; read from any thread.
	 *
	 * @return the count
	 */
	int reserved() {
		return reserved.get();
	}

	/**
	 * Holds a place among the key's run conversations; called by the run store under its lock ({@link TaskRuns#reserve}).
	 */
	void reserve() {
		reserved.incrementAndGet();
	}

	/**
	 * Gives back the place a call held, once the conversation it opened, if any, is counted among the open ones.
	 */
	void opened() {
		reserved.decrementAndGet();
	}

	/**
	 * Returns the web ids of the conversations the run has open, by key, in the order they were opened.
	 *
	 * @return a copy; never {@code null}
	 */
	@Nonnull Map<String, String> openWebIds() {
		return new LinkedHashMap<>(open);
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
	 * Makes one engine call for a Java task, within the budget, as {@link #step} does, except that a hold or a question
	 * is refused rather than waited for: a Java task runs to its end in one exchange (review minor 11).
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the tool's arguments, as values JSON writes; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws LimitReachedException as {@link #step} throws it
	 * @throws CallRefusedException for a refusal, a hold or a question included, with its detail less any question id,
	 * 			or for a call that threw ({@value DefaultTaskRunner#EXCEPTION_CODE})
	 */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return perform(tool, arguments, false);
	}

	/**
	 * Makes one engine call of a statement, within the budget, and records what an {@value AgentToolNames#OK} or
	 * {@value AgentToolNames#SAVE} saved; an {@value AgentToolNames#OK} on a conversation with no observation since it
	 * changed observes it first, as another engine call, for the saved record's document. The call carries the reply
	 * set for its tool ({@link #reply}), once. Once the person confirmed the run, a confirmation text they were shown is
	 * confirmed and a hold within what they were shown is confirmed in-process ({@link Scope}).
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the tool's arguments, as values JSON writes; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws LimitReachedException if the run reached a limit already, the call would go over the budget (or open a
	 * 			conversation that would make the principal keep more than {@link AgentConversations#MAX_PER_PRINCIPAL},
	 * 			or the principal's runs hold more than {@value TaskRuns#MAX_RUN_CONVERSATIONS}), or it opened a
	 * 			conversation over the budget (which is then open, for {@link #cancelOpen()} to end)
	 * @throws CallWaitsException for a hold the run does not confirm itself, or a question of application code
	 * @throws CallRefusedException for a refusal, with its detail less any question id, for a call that threw
	 * 			({@value DefaultTaskRunner#EXCEPTION_CODE}), or for a question the person declined ({@value #DECLINED})
	 */
	@Nonnull Map<String, Object> step(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return perform(tool, arguments, true);
	}

	/**
	 * Makes one engine call, as {@link #call} or {@link #step} says.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param step {@code true} for a statement's call, which can wait; {@code false} for a Java task's
	 * @return the tool's result; never {@code null}
	 */
	private @Nonnull Map<String, Object> perform(@Nonnull String tool, @Nonnull Map<String, Object> arguments, boolean step) {
		Reply carried = takeReply(tool);
		// a reply carries the arguments the engine bound its confirmation or question to
		Map<String, Object> wire = (carried == null) ? json(arguments) : new LinkedHashMap<>(carried.wire());
		// an OK answers no observation of what it saved: the record's is the one before it, observed first if need be
		Map<String, Object> before = AgentToolNames.OK.equals(tool) ? before(wire) : null;
		checkReached();
		boolean reserving = mayOpen(tool);
		if (reserving) {
			// holds a place among the key's run conversations until follow counts what the call opened
			try {
				TaskRuns.reserve(principal.key(), this);
			}
			catch (LimitReachedException e) {
				throw reach(e);
			}
		}
		try {
			count(tool);
			return result(tool, wire, carried, before, step);
		}
		finally {
			if (reserving) {
				opened();
			}
		}
	}

	/**
	 * Makes a counted engine call and reads its answer, as {@link #perform} says.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the call's arguments, as sent; never {@code null}
	 * @param carried the reply the call carries, or {@code null} for none
	 * @param before for an {@value AgentToolNames#OK}, the observation of what it saves, else {@code null}
	 * @param step {@code true} for a statement's call, which can wait; {@code false} for a Java task's
	 * @return the tool's result; never {@code null}
	 */
	private @Nonnull Map<String, Object> result(@Nonnull String tool,
												@Nonnull Map<String, Object> wire,
												@Nullable Reply carried,
												@Nullable Map<String, Object> before,
												boolean step) {
		AgentAnswer answer = invoke(tool, wire, carried);
		if ((carried != null) && carried.question() && (carried.code() == null)) {
			// the question is used up, and nothing ran: the step fails as the person declined it
			throw new CallRefusedException(DECLINED, "The person declined the question of the " + tool + ", so nothing ran", null);
		}
		if (step) {
			answer = settle(tool, wire, answer);
		}
		String code = answer.code();
		if (code != null) {
			if (step && ((answer.confirmation() != null) || (answer.question() != null))) {
				throw new CallWaitsException(answer, tool, wire);
			}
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
	 * Takes the reply the next call of a tool carries, if it is for this tool.
	 *
	 * @param tool the tool being called; never {@code null}
	 * @return the reply, now used up, or {@code null} for none for this tool
	 */
	private @Nullable Reply takeReply(@Nonnull String tool) {
		Reply carried = reply;
		if ((carried == null) || (! carried.tool().equals(tool))) {
			return null;
		}
		reply = null;
		return carried;
	}

	/**
	 * Settles a statement's refusals that the person's confirmation of the run already covers, at most
	 * {@value #MAX_SETTLES} times: a hold within what they were shown is confirmed for them, and a confirmation text
	 * they were shown is confirmed.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the call's arguments, as sent; never {@code null}
	 * @param first the call's answer; never {@code null}
	 * @return the last answer: a result, or a refusal the run does not settle itself; never {@code null}
	 */
	private @Nonnull AgentAnswer settle(@Nonnull String tool, @Nonnull Map<String, Object> wire, @Nonnull AgentAnswer first) {
		AgentAnswer result = first;
		AgentAnswer settled = settleOnce(tool, wire, result);
		for (int settles = 1; (settled != null) && (settles < MAX_SETTLES); settles++) {
			result = settled;
			settled = settleOnce(tool, wire, result);
		}
		return (settled == null) ? result : settled;
	}

	/**
	 * Settles one refusal as {@link #settle} says.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the call's arguments, as sent, gaining {@code confirmed} for a text the person was shown; never
	 * 			{@code null}
	 * @param answer the answer to settle; never {@code null}
	 * @return the answer of the call made again, or {@code null} if the answer is not one the run settles itself
	 */
	private @Nullable AgentAnswer settleOnce(@Nonnull String tool, @Nonnull Map<String, Object> wire, @Nonnull AgentAnswer answer) {
		String code = answer.code();
		AgentConfirmation confirmation = answer.confirmation();
		Scope confirmed = scope;
		if (AgentRefusal.HUMAN_CONFIRMATION_REQUIRED.equals(code) && (confirmation != null)) {
			Map<String, Integer> operations = confirmation.operations();
			if ((confirmed == null) || (! confirmed.covers(operations))) {
				return null;
			}
			confirmed.use(operations);
			return again(tool, wire, new Reply(confirmation.id(), tool, false, null, wire));
		}
		if (AgentRefusal.CONFIRMATION_REQUIRED.equals(code) && shown(answer) && (! Boolean.TRUE.equals(wire.get(AgentToolNames.CONFIRMED_KEY)))) {
			wire.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			return again(tool, wire, null);
		}
		return null;
	}

	/**
	 * Indicates whether a {@value AgentRefusal#CONFIRMATION_REQUIRED} refusal asks a confirmation text the person was
	 * shown when they confirmed the run.
	 *
	 * @param answer the refusal; never {@code null}
	 * @return {@code true} if the run's confirmation showed its text
	 */
	private boolean shown(@Nonnull AgentAnswer answer) {
		Scope confirmed = scope;
		Map<String, Object> detail = answer.detail();
		return (confirmed != null) && (detail != null) && (detail.get(AgentRefusal.CONFIRM_KEY) instanceof String text) && confirmed.shows(text);
	}

	/**
	 * Makes a statement's call again in-process, confirmed, within the budget.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the call's arguments; never {@code null}
	 * @param with the run's own confirmation of the call's hold, or {@code null} to call it again
	 * @return the answer; never {@code null}
	 */
	private @Nonnull AgentAnswer again(@Nonnull String tool, @Nonnull Map<String, Object> wire, @Nullable Reply with) {
		count(tool);
		return invoke(tool, wire, with);
	}

	/**
	 * Counts an engine call against the budget, before it is made.
	 *
	 * @param tool the tool; never {@code null}
	 * @throws LimitReachedException if the run reached a limit already, or the call would go over the budget
	 */
	private void count(@Nonnull String tool) {
		checkReached();
		checkTime();
		int maxSteps = budget.maxSteps();
		if (steps >= maxSteps) {
			throw reach(new LimitReachedException(MAX_STEPS, maxSteps, "The run made more than " + maxSteps + " engine calls"));
		}
		if (AgentToolNames.OPEN.equals(tool) && (open.size() >= budget.maxOpenConversations())) {
			throw reach(tooManyConversations());
		}
		if (mayOpen(tool)) {
			String principalKey = principal.key();
			if (AgentConversations.count(principalKey) >= AgentConversations.MAX_PER_PRINCIPAL) {
				throw reach(new LimitReachedException(MAX_OPEN_CONVERSATIONS,
														AgentConversations.MAX_PER_PRINCIPAL,
														"The agent has " + AgentConversations.MAX_PER_PRINCIPAL +
															" conversations open, the most it keeps: another would make it forget its oldest"));
			}
		}
		int stepsPerMinute = budget.stepsPerMinute();
		int retryAfterSeconds = STEP_COUNTER.count(userKey, stepsPerMinute, System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			throw reach(new LimitReachedException(STEPS_PER_MINUTE,
													stepsPerMinute,
													"The user's task runs made more than " + stepsPerMinute +
														" engine calls a minute; try again in " + retryAfterSeconds + " seconds"));
		}
		steps++;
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
			result = perform(AgentToolNames.OBSERVE, arguments, false);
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
	 * Calls the agent service as the run's principal on the caller's persistence, carrying a confirmation or answer if
	 * there is one, then makes the caller's persistence the thread's again, rolls its transaction back and begins
	 * another, as {@code InProcessAgentEndpoint} does.
	 *
	 * @param tool the tool; never {@code null}
	 * @param wire the arguments, as JSON reads them; never {@code null}
	 * @param with the confirmation or answer the call carries, or {@code null} for none
	 * @return the answer; never {@code null}
	 * @throws CallRefusedException {@value DefaultTaskRunner#EXCEPTION_CODE} for a call that threw, logged at WARN
	 */
	private @Nonnull AgentAnswer invoke(@Nonnull String tool, @Nonnull Map<String, Object> wire, @Nullable Reply with) {
		AgentService service = EXT.getAgentService();
		try {
			if (with == null) {
				return service.call(principal, tool, wire);
			}
			String id = with.id();
			return with.question() ?
					service.answer(principal, id, with.code(), tool, wire) :
					service.confirm(principal, id, tool, wire);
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
		openCount.set(open.size());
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
	 * Returns the run's pending changes, as a preview and the person's confirmation of a run show them: each
	 * conversation the run has open, in the order opened, observed with its changes ({@value AgentToolNames#OBSERVE}
	 * with {@value AgentToolNames#CHANGES_KEY}), outside the budget, as its web id, module, document, title,
	 * {@value AgentToolNames#CHANGES_KEY} and {@value AgentToolNames#HIDDEN_CHANGES_KEY}.
	 *
	 * @return a new list; never {@code null}
	 * @throws IllegalStateException if a conversation the run has open cannot be observed, which only a fault can make
	 * 			so while the run's request holds it
	 */
	@Nonnull List<Map<String, Object>> pending() {
		List<Map<String, Object>> result = new ArrayList<>(open.size());
		AgentService service = EXT.getAgentService();
		for (String webId : open.values()) {
			Map<String, Object> arguments = new LinkedHashMap<>(4);
			arguments.put(AgentToolNames.CONVERSATION_KEY, webId);
			arguments.put(AgentToolNames.CHANGES_KEY, Boolean.TRUE);
			AgentAnswer answer;
			try {
				answer = service.call(principal, AgentToolNames.OBSERVE, arguments);
			}
			finally {
				restore();
			}
			Map<String, Object> observed = answer.result();
			if (observed == null) {
				throw new IllegalStateException("A conversation of the run could not be observed: " + answer.code());
			}
			Map<String, Object> entry = new LinkedHashMap<>(8);
			entry.put(AgentToolNames.CONVERSATION_KEY, observed.get(AgentToolNames.CONVERSATION_KEY));
			entry.put(AgentToolNames.MODULE_KEY, observed.get(AgentToolNames.MODULE_KEY));
			entry.put(AgentToolNames.DOCUMENT_KEY, observed.get(AgentToolNames.DOCUMENT_KEY));
			entry.put(AgentToolNames.TITLE_KEY, observed.get(AgentToolNames.TITLE_KEY));
			entry.put(AgentToolNames.CHANGES_KEY, observed.get(AgentToolNames.CHANGES_KEY));
			entry.put(AgentToolNames.HIDDEN_CHANGES_KEY, observed.get(AgentToolNames.HIDDEN_CHANGES_KEY));
			result.add(entry);
		}
		return result;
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
			openCount.set(open.size());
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
