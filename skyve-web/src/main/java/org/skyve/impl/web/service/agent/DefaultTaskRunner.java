package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.TaskRunner;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskHold;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskOutput;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.web.service.agent.AttributeSchemas.Shape;
import org.skyve.impl.web.service.agent.TaskFailures.CleanupFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.ExpressionFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Frame;
import org.skyve.impl.web.service.agent.TaskInterpreter.Resume;
import org.skyve.impl.web.service.agent.TaskInterpreter.RunWaitsException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Wait;
import org.skyve.impl.web.service.agent.TaskInterpreter.WaitKind;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs a task for {@value AgentToolNames#RUN_TASK}: in-process, each statement as its engine call through
 * {@link org.skyve.agent.AgentService#call} as the caller ({@link TaskCaller}), interpreted by a
 * {@link TaskInterpreter}, or a Java task's class through its {@link org.skyve.metadata.task.TaskContext}; and resumes
 * a run that waits, for {@link #answer}, {@link #confirm} and {@link #end}.
 *
 * <p>Before any step: the task is found through the catalogue as the caller sees it ({@value AgentRefusal#NOT_FOUND}
 * for one that is unknown or not theirs to see), checked ({@link AgentTasks#check}: its file read, validated, and its
 * scan with Java actions' policies; {@value #TASK_INVALID} with {@code detail.problems}), and its inputs decoded by
 * their wire types and checked: unknown or missing ones, and a collection over its {@code max},
 * {@value AgentRefusal#BAD_REQUEST}; a value of the wrong type {@value AgentRefusal#TYPE_MISMATCH}. The run is then
 * kept in the run store ({@link TaskRuns}), whose caps across the caller's key refuse it {@value #TASK_LIMIT}.
 *
 * <p>A run answers {@code {run, status: "done", outputs, saved: [{module, document, bizId}]}}: the run's id, the
 * outputs the steps assigned (by a {@code get}, {@code find}, {@code ask} or {@code call} variable of the output's
 * name, or a Java task's answer; one not assigned is left out), each as its declared type's wire value, and the records
 * saved, in order. Or it fails: a refusal of a step, a {@code find} that found none ({@value #NO_MATCH}) or more than
 * 20 ({@value #TOO_MANY}), a declined question ({@value TaskCaller#DECLINED}), a {@code fail} ({@value #FAIL_CODE}) or a
 * call that threw ({@value #EXCEPTION_CODE}), each {@value #TASK_FAILED} with the step's path and statement and, under
 * {@value #CAUSE_KEY}, the inner code, message and detail. An expression that fails is {@value #TASK_EXPRESSION}, a
 * limit of the budget {@value #TASK_LIMIT}. The task's {@code onFailure} runs after a failure or an expression's, not
 * after a limit; a failure inside it answers {@value #TASK_FAILED} with both, the second under {@value #CLEANUP_KEY}
 * with its own code and message. Every detail names the run.
 *
 * <p>Or it waits, keeping its place, conversations and budget in the run store: at an {@code ask} or a {@code find}
 * with 2 to 20 candidates, and at a question application code asked inside it, {@value AgentAnswer#QUESTION_PENDING}
 * with the question under the runner's own id (answered by the agent's {@value AgentToolNames#ANSWER} without
 * {@code c}, or by the person through elicitation); at a hold inside it, {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED}
 * with the engine's confirmation under the runner's id; confirmed {@code preview}, before its first committing
 * statement, {@code {run, status: "previewed", pending, stoppedBefore: {step, statement}, c}}, ended by
 * {@value AgentToolNames#END_TASK}; confirmed {@code human}, there, its own confirmation (P10 (a): {@link #confirm}).
 * A Java task's call still fails on a hold or a question. A reply to a wait that is gone answers
 * {@value AgentRefusal#CONFIRMATION_EXPIRED}, and an end of a run that is gone {@value #TASK_ENDED}.
 *
 * <p>Each call of a run is made as the caller with the run's {@code taskRun} ({@link AgentPrincipal#withTaskRun}): the
 * run's id, then the task's key, cut to {@value #MAX_TASK_RUN} characters, the id never cut; a resumed run's calls as
 * the resuming request's principal, with the same {@code taskRun}. When the run ends, done or not, every conversation
 * it still holds is cancelled.
 *
 * <p>Threading: thread-safe; it keeps no state, each run its own, in the run store, whose lock lets one request at a
 * time work on a run.
 */
public final class DefaultTaskRunner implements TaskRunner {
	/** The refusal code {@value}: a task that does not validate, with {@code detail.problems}. */
	public static final String TASK_INVALID = "taskInvalid";
	/** The refusal code {@value}: a step of the run failed, with the step and the inner code and message. */
	public static final String TASK_FAILED = "taskFailed";
	/** The refusal code {@value}: an expression of the run failed. */
	public static final String TASK_EXPRESSION = "taskExpression";
	/** The refusal code {@value}: the run reached a limit of its budget, or a cap of the run store. */
	public static final String TASK_LIMIT = "taskLimit";
	/** The refusal code {@value}: the run is gone: unknown, expired, or one of its conversations ended. */
	public static final String TASK_ENDED = "taskEnded";
	/** The inner code {@value}: a {@code find} that found nothing. */
	public static final String NO_MATCH = "noMatch";
	/**
	 * The inner code {@value}: a {@code find} inside an {@code onFailure}, which cannot ask, that found 2 to 20 records,
	 * with {@code detail.candidates}.
	 */
	public static final String AMBIGUOUS = "ambiguous";
	/** The inner code {@value}: a {@code find} that found more than 20 records. */
	public static final String TOO_MANY = "tooMany";
	/** The inner code {@value}: a {@code fail} statement. */
	public static final String FAIL_CODE = "fail";
	/** The inner code {@value}: an engine call or a Java task that threw, rather than refused. */
	public static final String EXCEPTION_CODE = "exception";
	/** The detail field {@value}: a task's problems. */
	public static final String PROBLEMS_KEY = "problems";
	/** The detail field {@value}: the records an ambiguous {@code find} found. */
	public static final String CANDIDATES_KEY = "candidates";
	/** The detail field {@value}: the path of the step that failed. */
	public static final String STEP_KEY = "step";
	/** The detail field {@value}: the statement of the step that failed. */
	public static final String STATEMENT_KEY = "statement";
	/** The detail field {@value}: the failure inside {@code onFailure}. */
	public static final String CLEANUP_KEY = "cleanup";
	/** The detail field {@value}: what made a step fail, its code, message and detail. */
	public static final String CAUSE_KEY = "cause";
	/** The {@value #CAUSE_KEY} field {@value}: the inner refusal's own detail. */
	public static final String DETAIL_KEY = "detail";
	/**
	 * The most {@code agent.task.maxOpenConversations} can be: the conversations a token keeps open, beyond which
	 * opening another forgets its oldest.
	 */
	public static final int MOST_OPEN_CONVERSATIONS = AgentConversations.MAX_PER_PRINCIPAL;
	/** The most characters of a run's {@code taskRun}, as its audit column holds. */
	public static final int MAX_TASK_RUN = 254;

	/** The most changes the run's confirmation lists. */
	private static final int MAX_LISTED_CHANGES = 20;

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultTaskRunner.class);

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Precondition: the thread's persistence is begun and its user is the principal's (as for
	 * 			{@link org.skyve.agent.AgentService#call}); after the run it is begun again, for the caller to roll back.
	 * 			The run is kept in the run store ({@link TaskRuns}) from its start, refused {@value #TASK_LIMIT} there
	 * 			at a cap of the caller's key. Every failure after the run starts carries the run's id and
	 * 			{@value AgentToolNames#SAVED_KEY}, the records its {@code ok}s and {@code save}s committed (which stay
	 * 			committed); an exception the runner does not expect is logged with the run's id and answered
	 * 			{@value #TASK_FAILED} with the cause {@value #EXCEPTION_CODE}, without its message, after the run's
	 * 			conversations are cancelled.
	 */
	@Override
	public @Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal, @Nonnull String task, @Nonnull Map<String, Object> inputs) {
		User user = principal.user();
		Customer customer = user.getCustomer();
		TaskEntry entry = AgentTasks.CATALOGUE.find(user, task);
		if (entry == null) {
			return new AgentAnswer(null, AgentRefusal.NOT_FOUND, "There is no task " + task);
		}
		String key = entry.key();
		AgentTasks.Checked checked = AgentTasks.check(customer, entry);
		List<TaskProblem> problems = checked.problems();
		if (! problems.isEmpty()) {
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(PROBLEMS_KEY, AgentTasks.problems(problems));
			return new AgentAnswer(null, TASK_INVALID, "The task " + key + " is not valid: describeTask lists its problems", detail, null, null);
		}
		Map<String, Object> variables;
		try {
			variables = inputs(customer, entry, inputs);
		}
		catch (AgentRefusal e) {
			return new AgentAnswer(null, e.getCode(), e.getMessage(), e.getDetail(), null, null);
		}

		String run = UUID.randomUUID().toString();
		long started = System.currentTimeMillis();
		String taskRun = taskRun(run, key);
		TaskCaller caller = new TaskCaller(principal.withTaskRun(taskRun), TaskCaller.Budget.current(), started);
		TaskInterpreter interpreter = new TaskInterpreter(caller);
		TaskConfirm confirm = entry.task().getConfirm();
		interpreter.confirmed(confirm);
		Frame frame = new Frame(entry, 0, "", variables, Set.of());
		TaskRun state = new TaskRun(run, entry, taskRun, caller, interpreter, frame, (confirm == TaskConfirm.human) ? checked.scan() : null);
		try {
			TaskRuns.start(state, started);
		}
		catch (LimitReachedException e) {
			return new AgentAnswer(null, TASK_LIMIT, message(e), describe(e), null, null);
		}
		return proceed(state, started, null);
	}

	/**
	 * Runs a run, or resumes it from its wait, until it ends or waits again: answers its outputs, its failure or its
	 * wait. A run that ends, any way, has every conversation it still holds cancelled and leaves the run store; a run
	 * that waits keeps them, and is given back to the store with a new id for its wait.
	 *
	 * @param state the run, busy, its caller bound to this request; never {@code null}
	 * @param started when this request's work on the run started, in epoch milliseconds
	 * @param code for a resumed run, the chosen code, or {@code null} for a decline or a confirmation; ignored when
	 * 			the run starts
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer proceed(@Nonnull TaskRun state, long started, @Nullable String code) {
		String run = state.getId();
		TaskEntry entry = state.getEntry();
		String key = entry.key();
		TaskCaller caller = state.getCaller();
		TaskInterpreter interpreter = state.getInterpreter();
		Frame frame = state.getFrame();
		AgentPrincipal principal = caller.getPrincipal();
		User user = principal.user();
		Customer customer = user.getCustomer();
		Deque<Resume> cursor = state.cursor;
		Wait waited = state.wait;
		state.cursor = null;
		state.wait = null;
		AgentAnswer result;
		String outcome = "failed";
		boolean waits = false;
		try {
			if ((cursor == null) || (waited == null)) {
				interpreter.run(frame);
			}
			else {
				interpreter.resume(cursor, waited, code);
			}
			Map<String, Object> done = new LinkedHashMap<>(8);
			done.put(AgentToolNames.RUN_KEY, run);
			done.put(AgentToolNames.STATUS_KEY, AgentToolNames.DONE_STATUS);
			done.put(AgentToolNames.OUTPUTS_KEY, outputs(customer, entry, frame.getVariables()));
			result = new AgentAnswer(ran(done, state), null, null);
			outcome = AgentToolNames.DONE_STATUS;
		}
		catch (RunWaitsException e) {
			try {
				result = suspend(state, e);
				waits = true;
				outcome = e.getWait().kind().name();
			}
			catch (RuntimeException fault) {
				// a fault answering the wait (such as reading the pending changes) ends the run as any fault of the runner
				outcome = TASK_FAILED;
				result = unexpected(state, key, fault);
			}
		}
		catch (StepFailedException | ExpressionFailedException | LimitReachedException e) {
			outcome = code(e);
			result = new AgentAnswer(null, outcome, message(e), ran(describe(e), state), null, null);
		}
		catch (CleanupFailedException e) {
			RuntimeException failure = e.getFailure();
			Map<String, Object> detail = describe(failure);
			RuntimeException cleanup = e.getCleanup();
			Map<String, Object> cleanupDetail = new LinkedHashMap<>(8);
			cleanupDetail.put(AgentToolNames.CODE_KEY, code(cleanup));
			cleanupDetail.put(AgentToolNames.MESSAGE_KEY, message(cleanup));
			cleanupDetail.putAll(describe(cleanup));
			detail.put(CLEANUP_KEY, cleanupDetail);
			outcome = TASK_FAILED;
			result = new AgentAnswer(null, TASK_FAILED, message(failure) + "; then its onFailure failed too", ran(detail, state), null, null);
		}
		catch (RuntimeException e) {
			outcome = TASK_FAILED;
			result = unexpected(state, key, e);
		}
		finally {
			if (! waits) {
				end(state);
			}
			if (LOGGER.isDebugEnabled()) {
				LOGGER.debug("Agent task run {} of {} by {} as {} {} in {} ms",
								run,
								OWASP.sanitiseLog(key),
								OWASP.sanitiseLog(principal.key()),
								OWASP.sanitiseLog(user.getName()),
								outcome,
								Long.valueOf(System.currentTimeMillis() - started));
			}
		}
		return result;
	}

	/**
	 * Answers a fault of the runner, not of the task: the agent hears the run and what it saved, the log the rest.
	 *
	 * @param state the run; never {@code null}
	 * @param key the task's key; never {@code null}
	 * @param fault the fault; never {@code null}
	 * @return the answer, {@value #TASK_FAILED} with the cause {@value #EXCEPTION_CODE}; never {@code null}
	 */
	private static @Nonnull AgentAnswer unexpected(@Nonnull TaskRun state, @Nonnull String key, @Nonnull RuntimeException fault) {
		String run = state.getId();
		if (LOGGER.isWarnEnabled()) {
			LOGGER.warn("Agent task run {} of {} failed unexpectedly", run, OWASP.sanitiseLog(key), fault);
		}
		Map<String, Object> cause = new LinkedHashMap<>(4);
		cause.put(AgentToolNames.CODE_KEY, EXCEPTION_CODE);
		cause.put(AgentToolNames.MESSAGE_KEY, "The run failed unexpectedly; the server's log has run " + run);
		Map<String, Object> detail = new LinkedHashMap<>(4);
		detail.put(CAUSE_KEY, cause);
		return new AgentAnswer(null, TASK_FAILED, "The task failed unexpectedly", ran(detail, state), null, null);
	}

	/**
	 * Adds to a run's answer or failure the records it saved, in order, and, unless it has it, the run's id.
	 *
	 * @param answer the answer's result or the failure's detail; never {@code null}, and added to
	 * @param state the run; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull Map<String, Object> ran(@Nonnull Map<String, Object> answer, @Nonnull TaskRun state) {
		answer.putIfAbsent(AgentToolNames.RUN_KEY, state.getId());
		answer.put(AgentToolNames.SAVED_KEY, state.getCaller().getSaved());
		return answer;
	}

	/**
	 * Ends a run: cancels every conversation it still holds and forgets it.
	 *
	 * @param state the run, busy, its caller bound to this request; never {@code null}
	 */
	private static void end(@Nonnull TaskRun state) {
		try {
			state.getCaller().cancelOpen();
		}
		finally {
			TaskRuns.remove(state);
		}
	}

	/**
	 * Gives a run that waits back to the run store, and answers its wait: the run's own question ({@code ask}, or a
	 * {@code find} with several candidates) or one application code asked inside it,
	 * {@value AgentAnswer#QUESTION_PENDING} with the question under a new id; a hold inside it,
	 * {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED} with the engine's confirmation under a new id, its operations
	 * kept; at the first committing statement of a run confirmed {@code preview}, the preview; of a run confirmed
	 * {@code human}, the run's confirmation ({@link #confirmation}), with the conversation it stopped on as {@code c}
	 * (an edit to it before the person confirms expires the confirmation). An inner call's id never leaves the run
	 * store.
	 *
	 * @param state the run; never {@code null}
	 * @param waits the run's wait, with its cursor; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer suspend(@Nonnull TaskRun state, @Nonnull RunWaitsException waits) {
		Wait wait = waits.getWait();
		Deque<Resume> cursor = waits.getCursor();
		String step = wait.step();
		String statement = wait.statement();
		WaitKind kind = wait.kind();
		if ((kind == WaitKind.ASK) || (kind == WaitKind.ASKED)) {
			return asks(state, wait, kind, cursor, where(state, step, statement));
		}
		if (kind == WaitKind.HELD) {
			return holds(state, wait, cursor, where(state, step, statement));
		}
		if (state.getEntry().task().getConfirm() == TaskConfirm.preview) {
			return previews(state, wait, cursor, step, statement);
		}
		return confirms(state, wait, cursor, where(state, step, statement));
	}

	/**
	 * Returns the detail of a run's wait: the run, and the step and statement it waits at.
	 *
	 * @param state the run; never {@code null}
	 * @param step the step's path; never {@code null}
	 * @param statement the step's statement; never {@code null}
	 * @return a new map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> where(@Nonnull TaskRun state, @Nonnull String step, @Nonnull String statement) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.RUN_KEY, state.getId());
		result.put(STEP_KEY, step);
		result.put(STATEMENT_KEY, statement);
		return result;
	}

	/**
	 * Answers a run's question, its own or one application code asked inside it, under a new id, as {@link #suspend}
	 * says.
	 *
	 * @param state the run; never {@code null}
	 * @param wait the wait; never {@code null}
	 * @param kind the wait's kind: {@link WaitKind#ASK} or {@link WaitKind#ASKED}; never {@code null}
	 * @param cursor where the run stands; never {@code null}
	 * @param detail the wait's detail ({@link #where}); never {@code null}, and added to
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer asks(@Nonnull TaskRun state,
												@Nonnull Wait wait,
												@Nonnull WaitKind kind,
												@Nonnull Deque<Resume> cursor,
												@Nonnull Map<String, Object> detail) {
		String id = UUID.randomUUID().toString();
		AgentQuestion question;
		if (kind == WaitKind.ASK) {
			question = new AgentQuestion(id, Objects.requireNonNull(wait.title()), Objects.requireNonNull(wait.message()), wait.options(), List.of());
		}
		else {
			AgentQuestion inner = Objects.requireNonNull(Objects.requireNonNull(wait.call()).getAnswer().question(), "The question of a call that asked");
			question = new AgentQuestion(id, inner.title(), inner.message(), inner.options(), inner.aborts());
		}
		detail.put(AgentRefusal.PENDING_QUESTION_KEY, DefaultAgentService.observed(question));
		detail.put(AgentRefusal.ASKED_KEY, Boolean.TRUE);
		AgentAnswer result = new AgentAnswer(null,
												AgentAnswer.QUESTION_PENDING,
												"The task run asks a question and waits for its answer: ask your user, then call answer with the question's id and their choice (no c)",
												detail,
												null,
												question);
		wait(state, wait, cursor, id, result, TaskRuns.WAIT_MILLIS);
		return result;
	}

	/**
	 * Answers a hold inside a run, the engine's confirmation under a new id, its operations kept, as {@link #suspend}
	 * says.
	 *
	 * @param state the run; never {@code null}
	 * @param wait the wait; never {@code null}
	 * @param cursor where the run stands; never {@code null}
	 * @param detail the wait's detail ({@link #where}); never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer holds(@Nonnull TaskRun state,
												@Nonnull Wait wait,
												@Nonnull Deque<Resume> cursor,
												@Nonnull Map<String, Object> detail) {
		String id = UUID.randomUUID().toString();
		AgentConfirmation inner = Objects.requireNonNull(Objects.requireNonNull(wait.call()).getAnswer().confirmation(), "The confirmation of a held call");
		String message = inner.message();
		AgentAnswer result = new AgentAnswer(null,
												AgentAnswer.HUMAN_CONFIRMATION_REQUIRED,
												"The task run waits for your user to confirm: " + message,
												detail,
												new AgentConfirmation(id, message, inner.title(), inner.operations()),
												null);
		wait(state, wait, cursor, id, result, TaskRuns.WAIT_MILLIS);
		return result;
	}

	/**
	 * Answers the preview of a run confirmed {@code preview}: its pending changes, where it stopped and the
	 * conversation it stopped on, for the agent to commit or discard, as {@link #suspend} says.
	 *
	 * @param state the run; never {@code null}
	 * @param wait the wait; never {@code null}
	 * @param cursor where the run stands; never {@code null}
	 * @param step the step it stopped before; never {@code null}
	 * @param statement that step's statement; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer previews(@Nonnull TaskRun state,
													@Nonnull Wait wait,
													@Nonnull Deque<Resume> cursor,
													@Nonnull String step,
													@Nonnull String statement) {
		Map<String, Object> previewed = new LinkedHashMap<>(8);
		previewed.put(AgentToolNames.RUN_KEY, state.getId());
		previewed.put(AgentToolNames.STATUS_KEY, AgentToolNames.PREVIEWED_STATUS);
		previewed.put(AgentToolNames.PENDING_KEY, state.getCaller().pending());
		Map<String, Object> stoppedBefore = new LinkedHashMap<>(4);
		stoppedBefore.put(STEP_KEY, step);
		stoppedBefore.put(STATEMENT_KEY, statement);
		previewed.put(AgentToolNames.STOPPED_BEFORE_KEY, stoppedBefore);
		String c = state.getInterpreter().currentWebId();
		if (c != null) {
			previewed.put(AgentToolNames.CONVERSATION_KEY, c);
		}
		wait(state, wait, cursor, null, null, TaskRuns.PREVIEW_MILLIS);
		return new AgentAnswer(previewed, null, null);
	}

	/**
	 * Answers the confirmation of a run confirmed {@code human} ({@link #confirmation}), with the conversation it
	 * stopped on for the agent to observe, as {@link #suspend} says.
	 *
	 * @param state the run; never {@code null}
	 * @param wait the wait; never {@code null}
	 * @param cursor where the run stands; never {@code null}
	 * @param detail the wait's detail ({@link #where}); never {@code null}, and added to
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer confirms(@Nonnull TaskRun state,
													@Nonnull Wait wait,
													@Nonnull Deque<Resume> cursor,
													@Nonnull Map<String, Object> detail) {
		String current = state.getInterpreter().currentWebId();
		if (current != null) {
			detail.put(AgentToolNames.CONVERSATION_KEY, current);
		}
		String id = UUID.randomUUID().toString();
		AgentAnswer result = new AgentAnswer(null,
												AgentAnswer.HUMAN_CONFIRMATION_REQUIRED,
												"The task run waits for your user to confirm it before it commits anything",
												detail,
												confirmation(state, id),
												null);
		wait(state, wait, cursor, id, result, TaskRuns.WAIT_MILLIS);
		return result;
	}

	/**
	 * Gives a waiting run back to the run store, its working time counted up to now.
	 *
	 * @param state the run; never {@code null}
	 * @param wait why it waits; never {@code null}
	 * @param cursor where it stands; never {@code null}
	 * @param id the id issued for its question or confirmation, or {@code null} for a preview
	 * @param asked what the run answers at its wait (its question or confirmation), or {@code null} for a preview
	 * @param millis how long the wait is kept
	 */
	private static void wait(@Nonnull TaskRun state,
								@Nonnull Wait wait,
								@Nonnull Deque<Resume> cursor,
								@Nullable String id,
								@Nullable AgentAnswer asked,
								long millis) {
		long now = System.currentTimeMillis();
		state.getCaller().pause(now);
		TaskRuns.suspend(state, wait, cursor, id, asked, now + millis);
	}

	/**
	 * Builds the confirmation of a run confirmed {@code human}, at its first committing statement (P10 (a)), and keeps
	 * on the run what the person is shown ({@link TaskCaller.Scope}) and the digest of its open conversations: the
	 * pending changes so far; the view confirm texts the run will meet (from the task's scan); each {@code human}
	 * action it may reach, with how many times where the inputs fix it ({@link #actionCounts}), else as many times as
	 * the run reaches it; and that each delete is asked as it is met. The confirmation's operations are the actions
	 * with a count.
	 *
	 * @param state the run, confirmed {@code human}; never {@code null}
	 * @param id the id issued for the confirmation; never {@code null}
	 * @return the confirmation; never {@code null}
	 */
	private static @Nonnull AgentConfirmation confirmation(@Nonnull TaskRun state, @Nonnull String id) {
		TaskEntry entry = state.getEntry();
		String title = entry.title();
		TaskScan scan = Objects.requireNonNull(state.getScan(), "A human run's scan");
		TaskCaller caller = state.getCaller();
		StringBuilder message = new StringBuilder(512);
		message.append("Run the task ").append(title).append("? Nothing is committed until you confirm.");
		changes(message, caller.pending());
		List<String> texts = scan.confirms();
		if (! texts.isEmpty()) {
			message.append("\nIt will meet these confirmations:");
			for (String text : texts) {
				message.append("\n- ").append(text);
			}
		}
		Map<String, Integer> shown = new LinkedHashMap<>();
		Map<String, Integer> operations = new LinkedHashMap<>();
		if (actions(message, scan.holds(), actionCounts(state.getFrame()), shown, operations)) {
			message.append("\nEach delete is asked of you as the run meets it.");
		}
		state.shown = new TaskCaller.Scope(shown, new HashSet<>(texts));
		state.digest = AgentConversations.digest(state.getPrincipalKey(), caller.openWebIds().keySet());
		return new AgentConfirmation(id, message.toString(), "Run " + title, operations);
	}

	/**
	 * Appends to a run's confirmation each {@code human} action it may reach, with how many times where the inputs fix
	 * it, and keeps them in what the person is shown and, with a count, in the confirmation's operations.
	 *
	 * @param message the confirmation's message; never {@code null}
	 * @param holds the task's holds, from its scan; never {@code null}
	 * @param counts the task's action counts by action name ({@link #actionCounts}); never {@code null}
	 * @param shown the actions shown, by key, each with its count or {@code null}; never {@code null}, and added to
	 * @param operations the actions with a count, by key; never {@code null}, and added to
	 * @return {@code true} if the task may delete, as a delete is a hold of its own
	 */
	private static boolean actions(@Nonnull StringBuilder message,
									@Nonnull List<TaskHold> holds,
									@Nonnull Map<String, Integer> counts,
									@Nonnull Map<String, Integer> shown,
									@Nonnull Map<String, Integer> operations) {
		boolean result = false;
		for (TaskHold hold : holds) {
			if (hold.kind() == TaskHold.Kind.delete) {
				result = true;
			}
			else {
				String name = hold.name();
				Integer count = counts.get(name.substring(name.lastIndexOf('.') + 1));
				Integer fixed = ((count != null) && (count.intValue() >= 0)) ? count : null;
				if (shown.isEmpty()) {
					message.append("\nIt may run these actions that need your confirmation:");
				}
				shown.put(name, fixed);
				message.append("\n- ").append(name).append(": ").append(times(fixed));
				if (fixed != null) {
					operations.put(name, fixed);
				}
			}
		}
		return result;
	}

	/**
	 * Says how many times an action runs.
	 *
	 * @param fixed the number the inputs fix, or {@code null} for none
	 * @return the words; never {@code null}
	 */
	private static @Nonnull String times(@Nullable Integer fixed) {
		if (fixed == null) {
			return "as many times as the run reaches it";
		}
		return (fixed.intValue() == 1) ? "once" : (fixed + " times");
	}

	/**
	 * Appends the pending changes to a run's confirmation, up to {@value #MAX_LISTED_CHANGES}: each changed value with
	 * its record, and the rows a record gained and lost; with how many more there are, and how many no view shows.
	 *
	 * @param message the confirmation's message; never {@code null}
	 * @param pending the run's pending changes ({@link TaskCaller#pending()}); never {@code null}
	 */
	private static void changes(@Nonnull StringBuilder message, @Nonnull List<Map<String, Object>> pending) {
		List<String> lines = new ArrayList<>();
		long hidden = 0;
		for (Map<String, Object> conversation : pending) {
			hidden += conversationLines(lines, conversation);
		}
		if (lines.isEmpty() && (hidden == 0)) {
			message.append("\nNo changes are pending yet.");
			return;
		}
		message.append("\nPending changes:");
		int size = lines.size();
		for (int i = 0, l = Math.min(size, MAX_LISTED_CHANGES); i < l; i++) {
			message.append("\n- ").append(lines.get(i));
		}
		if (size > MAX_LISTED_CHANGES) {
			message.append("\n- and ").append(size - MAX_LISTED_CHANGES).append(" more");
		}
		if (hidden > 0) {
			message.append("\n- and ").append(hidden).append(" changes that no view shows");
		}
	}

	/**
	 * Adds the lines of one conversation's changes.
	 *
	 * @param lines the lines; never {@code null}
	 * @param conversation the conversation's pending changes, as {@link TaskCaller#pending()} lists them; never
	 * 			{@code null}
	 * @return how many of its changes no view shows
	 */
	private static long conversationLines(@Nonnull List<String> lines, @Nonnull Map<String, Object> conversation) {
		if (conversation.get(AgentToolNames.CHANGES_KEY) instanceof List<?> changes) {
			for (Object change : changes) {
				if (change instanceof Map<?, ?> bean) {
					changeLines(lines, bean);
				}
			}
		}
		return (conversation.get(AgentToolNames.HIDDEN_CHANGES_KEY) instanceof Number number) ? number.longValue() : 0;
	}

	/**
	 * Adds the lines of one changed record: each value, and each row gained or lost.
	 *
	 * @param lines the lines; never {@code null}
	 * @param bean the record's change, as {@value AgentToolNames#OBSERVE} lists it; never {@code null}
	 */
	private static void changeLines(@Nonnull List<String> lines, @Nonnull Map<?, ?> bean) {
		String recordName = bean.get(AgentToolNames.DOCUMENT_KEY) + (Boolean.TRUE.equals(bean.get(AgentToolNames.CREATED_KEY)) ? " (new)" : "");
		if (bean.get(AgentToolNames.VALUES_KEY) instanceof List<?> values) {
			for (Object value : values) {
				if (value instanceof Map<?, ?> change) {
					lines.add(recordName + ": " + change.get(AgentToolNames.BINDING_KEY) + " " + change.get(AgentToolNames.FROM_KEY) +
								" -> " + change.get(AgentToolNames.TO_KEY));
				}
			}
		}
		rowLines(lines, recordName, bean.get(AgentToolNames.ADDED_KEY), "gains a row in ");
		rowLines(lines, recordName, bean.get(AgentToolNames.REMOVED_KEY), "loses a row in ");
	}

	/**
	 * Adds the lines of the rows a record gained or lost.
	 *
	 * @param lines the lines; never {@code null}
	 * @param recordName the record's name in a line; never {@code null}
	 * @param rows the rows, each its binding and bizId, or {@code null}
	 * @param verb what happened to each, ending in a space; never {@code null}
	 */
	private static void rowLines(@Nonnull List<String> lines, @Nonnull String recordName, @Nullable Object rows, @Nonnull String verb) {
		if (rows instanceof List<?> list) {
			for (Object row : list) {
				if (row instanceof Map<?, ?> entry) {
					lines.add(recordName + ' ' + verb + entry.get(AgentToolNames.BINDING_KEY));
				}
			}
		}
	}

	/**
	 * Counts the {@code action} statements of a task by action name, each times the items of every {@code forEach}
	 * over an input around it (the inputs fix those); an action inside a {@code forEach} over a grid or a variable has
	 * no fixed count ({@code -1}). Both branches of an {@code if} count, and the {@code onFailure}'s statements, so a
	 * count is the most the statements can run; an action reached only through a handler or a {@code call} is not
	 * counted (the run's confirmation shows it with no count).
	 *
	 * @param frame the task level the run was asked for, with its inputs; never {@code null}
	 * @return the counts by action name, {@code -1} for none fixed; never {@code null}
	 */
	static @Nonnull Map<String, Integer> actionCounts(@Nonnull Frame frame) {
		Map<String, Integer> result = new HashMap<>();
		TaskMetaData task = frame.entryTask();
		Map<String, Object> inputs = frame.getVariables();
		TaskStatements steps = task.getSteps();
		if (steps != null) {
			count(result, steps.getStatements(), inputs, 1);
		}
		TaskStatements onFailure = task.getOnFailure();
		if (onFailure != null) {
			count(result, onFailure.getStatements(), inputs, 1);
		}
		return result;
	}

	/**
	 * Counts the {@code action} statements of a list, as {@link #actionCounts} says.
	 *
	 * @param counts the counts so far, by action name; never {@code null}
	 * @param statements the statements; never {@code null}
	 * @param inputs the task's inputs; never {@code null}
	 * @param times how many times the list runs, or {@code -1} for no fixed number
	 */
	private static void count(@Nonnull Map<String, Integer> counts,
								@Nonnull List<TaskStatement> statements,
								@Nonnull Map<String, Object> inputs,
								int times) {
		for (TaskStatement statement : statements) {
			if (statement instanceof TaskActionStatement action) {
				addCount(counts, action.getName(), times);
			}
			else if (statement instanceof TaskIfStatement branch) {
				count(counts, branch.getThen().getStatements(), inputs, times);
				TaskStatements otherwise = branch.getElse();
				if (otherwise != null) {
					count(counts, otherwise.getStatements(), inputs, times);
				}
			}
			else if (statement instanceof TaskForEachStatement loop) {
				count(counts, loop.getStatements(), inputs, loopTimes(loop, inputs, times));
			}
		}
	}

	/**
	 * Adds the times an action runs to its count.
	 *
	 * @param counts the counts so far, by action name; never {@code null}
	 * @param name the action's name; never {@code null}
	 * @param times how many times it runs here, or {@code -1} for no fixed number, which its count then becomes
	 */
	private static void addCount(@Nonnull Map<String, Integer> counts, @Nonnull String name, int times) {
		Integer count = counts.get(name);
		int sofar = (count == null) ? 0 : count.intValue();
		counts.put(name, Integer.valueOf(((times >= 0) && (sofar >= 0)) ? (sofar + times) : -1));
	}

	/**
	 * Returns how many times a {@code forEach}'s body runs: the items of the input it iterates over, times how many
	 * times the loop runs.
	 *
	 * @param loop the loop; never {@code null}
	 * @param inputs the task's inputs; never {@code null}
	 * @param times how many times the loop runs, or {@code -1} for no fixed number
	 * @return the times, or {@code -1} for no fixed number (a loop over a binding, or one that runs no fixed number)
	 */
	private static int loopTimes(@Nonnull TaskForEachStatement loop, @Nonnull Map<String, Object> inputs, int times) {
		String input = loop.getInput();
		int items = ((input != null) && (inputs.get(input) instanceof List<?> list)) ? list.size() : -1;
		return ((times < 0) || (items < 0)) ? -1 : (times * items);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The run is taken from the run store, busy: unknown or expired answers {@value #TASK_ENDED}. Discarding
	 * 			ends any run of the caller's that is not busy: at its preview, or waiting for an answer or a person's
	 * 			confirmation, whose wait is withdrawn (a later reply to it answers
	 * 			{@value AgentRefusal#CONFIRMATION_EXPIRED}); it answers {@value AgentToolNames#DISCARDED_STATUS} with the
	 * 			records the run saved before it waited, which stay saved. Committing needs a run at its preview, else
	 * 			{@value AgentRefusal#BAD_REQUEST}, the run still waiting; one of whose conversations has ended is ended,
	 * 			answering {@value #TASK_ENDED}; else it is resumed as the caller, with the run's {@code taskRun}.
	 */
	@Override
	public @Nonnull AgentAnswer end(@Nonnull AgentPrincipal principal, @Nonnull String run, boolean commit) {
		long now = System.currentTimeMillis();
		TaskRun state = TaskRuns.takeRun(principal.key(), run, now);
		if (state == null) {
			return ended();
		}
		return resume(state, now, null, () -> ending(state, principal, commit, now));
	}

	/**
	 * Checks a run taken for {@link #end}, and ends it or binds it to the request that commits it.
	 *
	 * @param state the run, busy; never {@code null}
	 * @param principal the caller; never {@code null}
	 * @param commit {@code true} to commit
	 * @param now when the request started, in epoch milliseconds
	 * @return the answer of a run discarded, refused or ended, or {@code null} for one to commit
	 */
	private static @Nullable AgentAnswer ending(@Nonnull TaskRun state, @Nonnull AgentPrincipal principal, boolean commit, long now) {
		Wait wait = Objects.requireNonNull(state.wait, "A waiting run's wait");
		if (commit && ((wait.kind() != WaitKind.BOUNDARY) || (state.getEntry().task().getConfirm() != TaskConfirm.preview))) {
			TaskRuns.release(state);
			return new AgentAnswer(null,
									AgentRefusal.BAD_REQUEST,
									"The task run is not at a preview: it waits for an answer or for your user's confirmation, so only commit false ends it");
		}
		state.getCaller().resume(principal.withTaskRun(state.getTaskRun()), now);
		TaskRuns.resumed(state);
		if (! commit) {
			end(state);
			Map<String, Object> discarded = new LinkedHashMap<>(4);
			discarded.put(AgentToolNames.RUN_KEY, state.getId());
			discarded.put(AgentToolNames.STATUS_KEY, AgentToolNames.DISCARDED_STATUS);
			return new AgentAnswer(ran(discarded, state), null, null);
		}
		if (! isWhole(state)) {
			end(state);
			return ended();
		}
		return null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The run is taken from the run store, busy. An id of a question, or a reply to another call than the
	 * 			one whose answer issued the confirmation (its tool and the digest of its arguments, bound by the agent
	 * 			service: seam decision S-2), answers {@value AgentRefusal#CONFIRMATION_EXPIRED} and leaves the run
	 * 			waiting. The run's own confirmation answers it too, and ends the run, when one of its conversations
	 * 			changed since the person was asked (the digest). A run one of whose conversations has ended is ended,
	 * 			answering {@value #TASK_ENDED}.
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		long now = System.currentTimeMillis();
		TaskRun state = TaskRuns.takeWait(principal.key(), id, now);
		if (state == null) {
			return expired(false);
		}
		return resume(state, now, null, () -> confirming(state, principal, tool, arguments, now));
	}

	/**
	 * Checks a run taken for {@link #confirm}, and binds it to the request that resumes it.
	 *
	 * @param state the run, busy; never {@code null}
	 * @param principal the caller; never {@code null}
	 * @param tool the reply's tool; never {@code null}
	 * @param arguments the reply's arguments; never {@code null}
	 * @param now when the request started, in epoch milliseconds
	 * @return the answer of a reply refused or a run ended, or {@code null} for a run to resume
	 */
	private static @Nullable AgentAnswer confirming(@Nonnull TaskRun state,
													@Nonnull AgentPrincipal principal,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													long now) {
		WaitKind kind = Objects.requireNonNull(state.wait, "A waiting run's wait").kind();
		if (((kind != WaitKind.HELD) && (kind != WaitKind.BOUNDARY)) || (! isBound(state, tool, arguments))) {
			TaskRuns.release(state);
			return expired(false);
		}
		TaskCaller caller = state.getCaller();
		caller.resume(principal.withTaskRun(state.getTaskRun()), now);
		TaskRuns.resumed(state);
		if (! isWhole(state)) {
			end(state);
			return ended();
		}
		if (kind == WaitKind.BOUNDARY) {
			String digest = AgentConversations.digest(state.getPrincipalKey(), caller.openWebIds().keySet());
			if (! Objects.equals(digest, state.digest)) {
				end(state);
				Map<String, Object> detail = new LinkedHashMap<>(2);
				detail.put(AgentToolNames.RUN_KEY, state.getId());
				return new AgentAnswer(null,
										AgentRefusal.CONFIRMATION_EXPIRED,
										"A conversation of the task run changed while your user was asked, so the run has ended: run the task again",
										detail,
										null,
										null);
			}
			caller.confirmed(Objects.requireNonNull(state.shown, "What the person was shown"));
		}
		return null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The run is taken from the run store, busy. The agent's {@value AgentToolNames#ANSWER} names the wait
	 * 			itself by its {@code id}, and needs nothing more; any other reply is a person's, which must retry the call
	 * 			whose answer issued the question (bound as {@link #confirm} says), even a retry of an earlier
	 * 			{@value AgentToolNames#ANSWER}, else it answers {@value AgentRefusal#CONFIRMATION_EXPIRED}, as does an id
	 * 			that is not a question's. A code that is not one of the question's options (for a person, one that goes
	 * 			on) answers {@value AgentRefusal#BAD_REQUEST}; both leave the run waiting. A run one of whose
	 * 			conversations has ended is ended, answering {@value #TASK_ENDED}.
	 */
	@Override
	public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nullable String code,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		long now = System.currentTimeMillis();
		TaskRun state = TaskRuns.takeWait(principal.key(), id, now);
		if (state == null) {
			return expired(true);
		}
		return resume(state, now, code, () -> answering(state, principal, id, code, tool, arguments, now));
	}

	/**
	 * Checks a run taken for {@link #answer}, and binds it to the request that resumes it.
	 *
	 * @param state the run, busy; never {@code null}
	 * @param principal the caller; never {@code null}
	 * @param id the question's id; never {@code null}
	 * @param code the chosen code, or {@code null} for a decline
	 * @param tool the reply's tool; never {@code null}
	 * @param arguments the reply's arguments; never {@code null}
	 * @param now when the request started, in epoch milliseconds
	 * @return the answer of a reply refused or a run ended, or {@code null} for a run to resume
	 */
	private static @Nullable AgentAnswer answering(@Nonnull TaskRun state,
													@Nonnull AgentPrincipal principal,
													@Nonnull String id,
													@Nullable String code,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													long now) {
		AgentAnswer asked = state.asked;
		AgentQuestion question = (asked == null) ? null : asked.question();
		// the agent's answer names this wait; a person's retry of an earlier answer names that one's
		boolean agent = AgentToolNames.ANSWER.equals(tool) && id.equals(arguments.get(AgentToolNames.ID_KEY));
		if ((question == null) || ((! agent) && (! isBound(state, tool, arguments)))) {
			TaskRuns.release(state);
			return expired(true);
		}
		if (code != null) {
			List<String> codes = agent ? question.buttons() : question.goingOn();
			if (! codes.contains(code)) {
				TaskRuns.release(state);
				return new AgentAnswer(null, AgentRefusal.BAD_REQUEST, "The code must be one of the question's options " + codes);
			}
		}
		state.getCaller().resume(principal.withTaskRun(state.getTaskRun()), now);
		TaskRuns.resumed(state);
		if (! isWhole(state)) {
			end(state);
			return ended();
		}
		return null;
	}

	/**
	 * Resumes a run taken from the run store once a request's checks pass, else answers what they answered. A fault in
	 * the checks (a cache or a digest that fails) forgets the run and its conversations ({@link TaskRuns#abandon})
	 * before it is rethrown, so that a run is never left busy, which nothing could then end or expire.
	 *
	 * @param state the run, busy; never {@code null}
	 * @param now when the request started, in epoch milliseconds
	 * @param code the chosen code of an answer, or {@code null}
	 * @param checks the request's checks, which give the run back, end it or bind it to the request; never
	 * 			{@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer resume(@Nonnull TaskRun state, long now, @Nullable String code, @Nonnull Checks checks) {
		AgentAnswer refused;
		try {
			refused = checks.check();
		}
		catch (RuntimeException e) {
			// forgotten with its conversations (in-memory removals), never left busy
			TaskRuns.abandon(state);
			throw e;
		}
		return (refused == null) ? proceed(state, now, code) : refused;
	}

	/**
	 * The checks of a request that resumes or ends a run it took ({@link #resume}).
	 */
	@FunctionalInterface
	private interface Checks {
		/**
		 * Checks the request: gives the run back, ends it, or binds it to the request.
		 *
		 * @return the request's answer, or {@code null} for a run to resume
		 */
		@Nullable AgentAnswer check();
	}

	/**
	 * Returns the run whose question or confirmation an id names, if this node's run store keeps it for a principal
	 * key, so that a transport can name the run in what it answers for a person who declined the wait. It never uses
	 * the wait up.
	 *
	 * @param principalKey the caller's principal key; never {@code null}
	 * @param id the wait's id; never {@code null}
	 * @return the run's id, or {@code null} when the store keeps no such wait for the key
	 */
	public static @Nullable String runOf(@Nonnull String principalKey, @Nonnull String id) {
		return TaskRuns.runOf(principalKey, id, System.currentTimeMillis());
	}

	/**
	 * Returns what a run answered at the wait an id names (its question, or the confirmation it waits for), if this
	 * node's run store keeps the wait for a principal key, so that a transport can ask the person again when a retry
	 * answers nothing, rather than make the call afresh and run the task again. It never uses the wait up.
	 *
	 * @param principalKey the caller's principal key; never {@code null}
	 * @param id the wait's id; never {@code null}
	 * @return the answer, or {@code null} when the store keeps no such wait for the key
	 */
	public static @Nullable AgentAnswer askedOf(@Nonnull String principalKey, @Nonnull String id) {
		return TaskRuns.askedOf(principalKey, id, System.currentTimeMillis());
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Read from the run store ({@link TaskRuns#isWait}).
	 */
	@Override
	public boolean isRunWait(@Nonnull String principalKey, @Nonnull String id) {
		return TaskRuns.isWait(principalKey, id, System.currentTimeMillis());
	}

	/**
	 * Indicates whether a person's reply retries the call whose answer issued the wait: its tool, and the digest of its
	 * arguments, as the agent service bound them ({@link TaskRuns#bind}).
	 *
	 * @param state the run; never {@code null}
	 * @param tool the reply's tool; never {@code null}
	 * @param arguments the reply's arguments; never {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean isBound(@Nonnull TaskRun state, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return tool.equals(state.boundTool) && DefaultAgentService.digest(arguments).equals(state.boundDigest);
	}

	/**
	 * Indicates whether every conversation a waiting run keeps open is still kept for its key: one the agent's own
	 * conversations made the cache forget, or that expired or ended, ends the run.
	 *
	 * @param state the run; never {@code null}
	 * @return {@code true} if every one is
	 */
	private static boolean isWhole(@Nonnull TaskRun state) {
		String principalKey = state.getPrincipalKey();
		for (String key : state.getCaller().openWebIds().keySet()) {
			if (! AgentConversations.exists(principalKey, key)) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Builds the refusal of a run that is gone: unknown, not the caller's, expired, or ended as one of its
	 * conversations ended.
	 *
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentAnswer ended() {
		return new AgentAnswer(null,
								TASK_ENDED,
								"The task run has ended: it expired, a conversation of it ended, or it is not one of yours; run the task again");
	}

	/**
	 * Builds the refusal of a reply to a wait the runner does not keep, or not for this call.
	 *
	 * @param question {@code true} for an answer, {@code false} for a confirmation
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentAnswer expired(boolean question) {
		return new AgentAnswer(null,
								AgentRefusal.CONFIRMATION_EXPIRED,
								question ?
									"The task run's question has expired, was answered, or is not this call's: run the task again" :
									"The task run's confirmation has expired or was used: run the task again");
	}

	/**
	 * Returns a run's {@code taskRun}: its id, then its task's key, cut to {@value #MAX_TASK_RUN} characters.
	 *
	 * @param run the run's id; never {@code null}
	 * @param key the task's key; never {@code null}
	 * @return the value; never {@code null}
	 */
	static @Nonnull String taskRun(@Nonnull String run, @Nonnull String key) {
		String result = run + ' ' + key;
		return (result.length() > MAX_TASK_RUN) ? result.substring(0, Math.max(MAX_TASK_RUN, run.length())) : result;
	}

	/**
	 * Returns the top code of a run's failure.
	 *
	 * @param failure a {@link StepFailedException}, {@link ExpressionFailedException} or {@link LimitReachedException};
	 * 			never {@code null}
	 * @return {@value #TASK_FAILED}, {@value #TASK_EXPRESSION} or {@value #TASK_LIMIT}; never {@code null}
	 */
	private static @Nonnull String code(@Nonnull RuntimeException failure) {
		if (failure instanceof StepFailedException) {
			return TASK_FAILED;
		}
		return (failure instanceof ExpressionFailedException) ? TASK_EXPRESSION : TASK_LIMIT;
	}

	/**
	 * Returns the message of a run's failure.
	 *
	 * @param failure the failure; never {@code null}
	 * @return the message; never {@code null}
	 */
	private static @Nonnull String message(@Nonnull RuntimeException failure) {
		if (failure instanceof StepFailedException step) {
			return "The task failed at " + step.getStep() + " (" + step.getStatement() + "): " + step.getMessage();
		}
		return String.valueOf(failure.getMessage());
	}

	/**
	 * Describes a failure in a refusal's detail: a step's path, statement and {@value #CAUSE_KEY} (the inner code,
	 * message and detail, under keys of their own, as a transport puts the detail beside the top code and message); an
	 * expression's path and statement; or a limit's setting and value.
	 *
	 * @param failure a {@link StepFailedException}, {@link ExpressionFailedException} or {@link LimitReachedException};
	 * 			never {@code null}
	 * @return a new map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> describe(@Nonnull RuntimeException failure) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		if (failure instanceof StepFailedException step) {
			result.put(STEP_KEY, step.getStep());
			result.put(STATEMENT_KEY, step.getStatement());
			Map<String, Object> cause = new LinkedHashMap<>(4);
			cause.put(AgentToolNames.CODE_KEY, step.getCode());
			cause.put(AgentToolNames.MESSAGE_KEY, step.getMessage());
			Map<String, Object> inner = step.getDetail();
			if (inner != null) {
				cause.put(DETAIL_KEY, inner);
			}
			result.put(CAUSE_KEY, cause);
		}
		else if (failure instanceof ExpressionFailedException expression) {
			result.put(STEP_KEY, expression.getStep());
			result.put(STATEMENT_KEY, expression.getStatement());
		}
		else {
			LimitReachedException limit = (LimitReachedException) failure;
			result.put(AgentToolNames.LIMIT_KEY, limit.getLimit());
			result.put(AgentToolNames.VALUE_KEY, Integer.valueOf(limit.getValue()));
		}
		return result;
	}

	/**
	 * Decodes a call's inputs for a task, after a JSON round trip, as a transport reads them: each declared input by
	 * its wire type (an input not given takes its default, else is {@code null} unless required), a content input as
	 * its file, and a collection input as a list of its items' inputs, each as an expression sees it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param entry the task; never {@code null}
	 * @param inputs the inputs by name; never {@code null}
	 * @return the decoded inputs by name, every declared one present; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for an unknown or missing input or a collection over its
	 * 			{@code max}; {@value AgentRefusal#TYPE_MISMATCH} for a value of the wrong type;
	 * 			{@value #TASK_INVALID} for a default that is not a value of its input's type
	 */
	static @Nonnull Map<String, Object> inputs(@Nonnull Customer customer, @Nonnull TaskEntry entry, @Nonnull Map<String, Object> inputs) {
		return decode(customer, entry.module(), null, entry.task().getInputs(), TaskCaller.json(inputs), "");
	}

	/**
	 * Decodes inputs, or a collection item's.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the task's module, or the item document's; never {@code null}
	 * @param defaultDocument the item document, or {@code null}
	 * @param inputs the declared inputs; never {@code null}
	 * @param values the given values by name, as JSON reads them; never {@code null}
	 * @param prefix what the inputs' names are prefixed with in a refusal, such as {@code lines[2].}; never {@code null}
	 * @return the decoded values by name; never {@code null}
	 */
	private static @Nonnull Map<String, Object> decode(@Nonnull Customer customer,
														@Nonnull String moduleName,
														@Nullable Document defaultDocument,
														@Nonnull List<TaskInput> inputs,
														@Nonnull Map<String, Object> values,
														@Nonnull String prefix) {
		Set<String> names = new HashSet<>();
		for (TaskInput input : inputs) {
			names.add(input.getName());
		}
		for (String name : values.keySet()) {
			if (! names.contains(name)) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The task takes no input " + prefix + name);
			}
		}
		Map<String, Object> result = new LinkedHashMap<>();
		for (TaskInput input : inputs) {
			String name = input.getName();
			String label = prefix + name;
			Shape shape = AttributeSchemas.shape(customer, moduleName, defaultDocument, input);
			Object value = values.get(name);
			if (value == null) {
				String literal = input.getDefault();
				if (literal != null) {
					value = defaultValue(literal, shape.type(), label);
				}
				else if (AttributeSchemas.isRequired(input, shape)) {
					throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The input " + label + " is required");
				}
			}
			result.put(name, (value == null) ? null : decodeValue(customer, input, shape, value, label));
		}
		return result;
	}

	/**
	 * Decodes one given input value: a content input as its file, a collection input as its decoded items, anything
	 * else by its attribute, as an expression sees it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param input the input; never {@code null}
	 * @param shape its shape; never {@code null}
	 * @param value the value, as JSON reads it; never {@code null}
	 * @param label the input's name in a refusal; never {@code null}
	 * @return the decoded value, or {@code null} where the attribute's decoding gives none
	 * @throws AgentRefusal as {@link #inputs(Customer, TaskEntry, Map)}
	 */
	private static @Nullable Object decodeValue(@Nonnull Customer customer,
												@Nonnull TaskInput input,
												@Nonnull Shape shape,
												@Nonnull Object value,
												@Nonnull String label) {
		AttributeType type = shape.type();
		if (AgentValues.isContent(type)) {
			return file(value, label);
		}
		if (type == AttributeType.collection) {
			return items(customer, input, shape, value, label);
		}
		return AgentValues.decode(shape.attribute(), label, value);
	}

	/**
	 * Decodes a collection input's items, each an object of the input's nested inputs.
	 *
	 * @param customer the customer; never {@code null}
	 * @param input the collection input; never {@code null}
	 * @param shape its shape; never {@code null}
	 * @param value the value, as JSON reads it; never {@code null}
	 * @param label the input's name in a refusal; never {@code null}
	 * @return the decoded items; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#TYPE_MISMATCH} for a value that is not a list of objects;
	 * 			{@value AgentRefusal#BAD_REQUEST} for more items than the input's {@code max}
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull List<Object> items(@Nonnull Customer customer,
												@Nonnull TaskInput input,
												@Nonnull Shape shape,
												@Nonnull Object value,
												@Nonnull String label) {
		if (! (value instanceof List<?> items)) {
			throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, label + " is a list and cannot take " + value);
		}
		Integer max = input.getMax();
		int most = (max == null) ? AttributeSchemas.DEFAULT_MAX_ITEMS : max.intValue();
		if (items.size() > most) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, label + " takes at most " + most + " items");
		}
		Document element = AttributeSchemas.elementDocument(customer, shape);
		List<Object> result = new ArrayList<>(items.size());
		for (int i = 0, l = items.size(); i < l; i++) {
			String itemLabel = label + '[' + i + ']';
			if (! (items.get(i) instanceof Map<?, ?> item)) {
				throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, itemLabel + " is an object of its inputs");
			}
			result.add(decode(customer, element.getOwningModuleName(), element, input.getInputs(), (Map<String, Object>) item, itemLabel + '.'));
		}
		return result;
	}

	/**
	 * Returns an input's default as a caller would send it.
	 *
	 * @param literal the default; never {@code null}
	 * @param type the input's type; never {@code null}
	 * @param label the input's name; never {@code null}
	 * @return the value; never {@code null}
	 * @throws AgentRefusal {@value #TASK_INVALID} if the default is not a value of the type
	 */
	private static @Nonnull Object defaultValue(@Nonnull String literal, @Nonnull AttributeType type, @Nonnull String label) {
		try {
			return AttributeSchemas.wireDefault(literal, type);
		}
		catch (IllegalStateException e) {
			Map<String, Object> problem = new LinkedHashMap<>(4);
			problem.put(AgentToolNames.PATH_KEY, "inputs." + label);
			problem.put(AgentToolNames.CODE_KEY, "default");
			problem.put(AgentToolNames.MESSAGE_KEY, e.getMessage());
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(PROBLEMS_KEY, List.of(problem));
			throw new AgentRefusal(TASK_INVALID, "The default of the input " + label + " is not a " + type, detail);
		}
	}

	/**
	 * Checks a content input's value: an object of exactly {@code fileName}, {@code contentType} and {@code base64},
	 * each text, as {@value AgentToolNames#ATTACH} takes them.
	 *
	 * @param value the value; never {@code null}
	 * @param label the input's name; never {@code null}
	 * @return a copy of the file; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#TYPE_MISMATCH} for anything else
	 */
	private static @Nonnull Map<String, Object> file(@Nonnull Object value, @Nonnull String label) {
		if ((value instanceof Map<?, ?> file) && (file.size() == 3) &&
				(file.get(AgentContent.FILE_NAME_KEY) instanceof String fileName) &&
				(file.get(AgentContent.CONTENT_TYPE_KEY) instanceof String contentType) &&
				(file.get(AgentToolNames.BASE64_KEY) instanceof String base64)) {
			Map<String, Object> result = new LinkedHashMap<>(4);
			result.put(AgentContent.FILE_NAME_KEY, fileName);
			result.put(AgentContent.CONTENT_TYPE_KEY, contentType);
			result.put(AgentToolNames.BASE64_KEY, base64);
			return result;
		}
		throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH,
								label + " is a file: an object of fileName, contentType and base64, each text");
	}

	/**
	 * Returns the outputs a run assigned, each as its declared type's wire value, as JSON reads it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param entry the task; never {@code null}
	 * @param variables the task's variables at its end; never {@code null}
	 * @return the outputs by name, in contract order, those not assigned left out; never {@code null}
	 * @throws ExpressionFailedException for a value that is not one of its output's type
	 */
	private static @Nonnull Map<String, Object> outputs(@Nonnull Customer customer,
														@Nonnull TaskEntry entry,
														@Nonnull Map<String, Object> variables) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (TaskOutput output : entry.task().getOutputs()) {
			String name = output.getName();
			if (variables.containsKey(name)) {
				Object value = variables.get(name);
				AttributeType type = AttributeSchemas.shape(customer, entry.module(), output).type();
				result.put(name, AgentValues.isContent(type) ? file(value) : wire(type, value));
			}
		}
		return TaskCaller.json(result);
	}

	/**
	 * Returns a content or image output as {@value AgentToolNames#GET} answers a file, its name, content type and size:
	 * a file {@code get} read is that already; a content input given as the output has its base64 bytes replaced by
	 * their size, so that no run answers a file's bytes.
	 *
	 * @param value the variable's value, or {@code null}
	 * @return the file, or {@code null}
	 * @throws ExpressionFailedException for a value that is not a file, or bytes that are not base64
	 */
	private static @Nullable Object file(@Nullable Object value) {
		if (value == null) {
			return null;
		}
		if (! (value instanceof Map<?, ?> file)) {
			throw new ExpressionFailedException("A " + value.getClass().getSimpleName() + " value cannot be given as a file", null, null);
		}
		Object base64 = file.get(AgentToolNames.BASE64_KEY);
		if (base64 == null) {
			return file;
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentContent.FILE_NAME_KEY, file.get(AgentContent.FILE_NAME_KEY));
		result.put(AgentContent.CONTENT_TYPE_KEY, file.get(AgentContent.CONTENT_TYPE_KEY));
		try {
			result.put(AgentContent.SIZE_KEY, Long.valueOf(Base64.getDecoder().decode((String) base64).length));
		}
		catch (IllegalArgumentException e) {
			throw new ExpressionFailedException("The file " + file.get(AgentContent.FILE_NAME_KEY) + " is not base64: " + e.getMessage(), null, null);
		}
		return result;
	}

	/**
	 * Returns a value as a caller would send it for an attribute of a type: text, booleans and whole numbers as they
	 * are ({@link Integer} and {@link Short} as {@link Long}); a number for a decimal at the type's scale; a whole
	 * number for an integer; and a Skyve value ({@code DateOnly}, an enumeration, a bean) as
	 * {@link AgentValues#encode} writes it. The engine checks what it decodes.
	 *
	 * @param type the attribute's type; never {@code null}
	 * @param value the value, or {@code null}
	 * @return the wire value, or {@code null}
	 * @throws ExpressionFailedException for a value that cannot be written as the type: a decimal with more places
	 * 			than it keeps, a fraction for an integer, or an object of another type
	 */
	static @Nullable Object wire(@Nonnull AttributeType type, @Nullable Object value) {
		Object result = wholeNumber(value);
		if ((result == null) || (result instanceof String) || (result instanceof Boolean) || (result instanceof Map<?, ?>)) {
			return result;
		}
		try {
			return switch (type) {
				case integer, longInteger -> (result instanceof Number number) ? Long.valueOf(new BigDecimal(number.toString()).longValueExact()) : AgentValues.encode(type, result);
				case decimal2, decimal5, decimal10 -> AgentValues.encode(type, result);
				default -> (result instanceof Long) ? result : AgentValues.encode(type, result);
			};
		}
		catch (ClassCastException | IllegalStateException | ArithmeticException e) {
			throw new ExpressionFailedException("A " + result.getClass().getSimpleName() + " value cannot be given as a " + type + ": " + e.getMessage(), null, null);
		}
	}

	/**
	 * Returns a value as a caller would send it, by its Java type: text, booleans, numbers, lists and maps as they are
	 * ({@link Integer} and {@link Short} as {@link Long}), and a Skyve value as {@link AgentValues#encodeByJavaType}
	 * writes it.
	 *
	 * @param value the value, or {@code null}
	 * @return the wire value, or {@code null}
	 */
	static @Nullable Object wire(@Nullable Object value) {
		Object result = wholeNumber(value);
		if ((result instanceof Map<?, ?>) || (result instanceof List<?>)) {
			return result;
		}
		return AgentValues.encodeByJavaType(result);
	}

	/**
	 * Returns an {@link Integer}, {@link Short} or {@link Byte} as a {@link Long}, as JSON reads a whole number, and
	 * any other value as it is.
	 *
	 * @param value the value, or {@code null}
	 * @return the value; {@code null} for {@code null}
	 */
	private static @Nullable Object wholeNumber(@Nullable Object value) {
		if ((value instanceof Integer) || (value instanceof Short) || (value instanceof Byte)) {
			return Long.valueOf(((Number) value).longValue());
		}
		return value;
	}
}
