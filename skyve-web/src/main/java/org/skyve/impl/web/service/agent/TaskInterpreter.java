package org.skyve.impl.web.service.agent;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Consumer;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.TaskEntry;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.impl.metadata.behaviour.StatementHost;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskAddStatement;
import org.skyve.impl.metadata.task.TaskAskOption;
import org.skyve.impl.metadata.task.TaskAskStatement;
import org.skyve.impl.metadata.task.TaskCallResult;
import org.skyve.impl.metadata.task.TaskCallStatement;
import org.skyve.impl.metadata.task.TaskCallWith;
import org.skyve.impl.metadata.task.TaskCancelStatement;
import org.skyve.impl.metadata.task.TaskDeleteStatement;
import org.skyve.impl.metadata.task.TaskFailStatement;
import org.skyve.impl.metadata.task.TaskFindStatement;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskGetStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskNewStatement;
import org.skyve.impl.metadata.task.TaskOkStatement;
import org.skyve.impl.metadata.task.TaskOpenStatement;
import org.skyve.impl.metadata.task.TaskRemoveStatement;
import org.skyve.impl.metadata.task.TaskSaveStatement;
import org.skyve.impl.metadata.task.TaskSelectStatement;
import org.skyve.impl.metadata.task.TaskSetStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatementVisitor;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.metadata.task.TaskUnresolvedStatement;
import org.skyve.impl.metadata.task.TaskWhere;
import org.skyve.impl.metadata.task.TaskWhereOperator;
import org.skyve.impl.metadata.task.TaskWhereValue;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.task.TaskZoomOutStatement;
import org.skyve.impl.web.service.agent.TaskCaller.Reply;
import org.skyve.impl.web.service.agent.TaskFailures.CallRefusedException;
import org.skyve.impl.web.service.agent.TaskFailures.CallWaitsException;
import org.skyve.impl.web.service.agent.TaskFailures.ExpressionFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs a task's statements, each as its engine call or calls through the run's {@link TaskCaller}: the interpreter of
 * a file task, and of the tasks it {@code call}s, over the task statement visitor.
 *
 * <p>State: the conversations the run's statements work on, as a stack of keys (the current one on top: the last
 * opened, or the one a list grid's zoom or add moved to; one that ended is popped), each followed by its latest
 * {@code c} and observation in the caller; the task levels ({@link Frame}), each with its inputs and variables and
 * the conversations open when it started (its base); and the problems of each task called, found once a run. A
 * {@code call} runs its task in a new frame, starting with no record of its own, as the validator walks it: the
 * current record of a frame is never one of its base, so neither the called task's steps nor its {@code onFailure}
 * see or act on its caller's records. When it returns, or fails, every conversation it left open is cancelled
 * ({@link TaskCaller#cancelOpenedSince}), so that its caller's record is current again. What it saved stays saved. The
 * records saved are the caller's ({@link TaskCaller#getSaved()}).
 *
 * <p>Statements run against a {@link Host}, the task's {@link StatementHost}: {@code if}, {@code set} and
 * {@code forEach} run through {@link StatementHost#runIf}, {@link StatementHost#set} and
 * {@link StatementHost#runForEach}, so that they mean what behaviour's do. A host holds the names a {@code forEach}
 * item or {@code onFailure} defines, beside its frame's inputs and variables; a loop's body runs against a new host, so
 * its {@code var} is not defined after the loop. A statement that assigns a variable ({@code get}, {@code find},
 * {@code add}, a {@code call}'s result) assigns the name in the innermost scope that defines it, so that what it
 * assigns is what a later expression reads.
 *
 * <p>A step's path names it in its task: {@code steps[2]}, {@code steps[2].then[0]}, {@code steps[2].else[1]},
 * {@code steps[4].body[0]} in a {@code forEach}, {@code onFailure[0]}, and in a called task
 * {@code steps[5].call(kitchensink.Other).steps[0]}.
 *
 * <p>A run can wait ({@link Wait}): at an {@code ask}, a {@code find} with 2 to {@value #MAX_CANDIDATES} candidates, a
 * statement's call held for the person's confirmation or asking a question of application code, and, for a run
 * confirmed {@code preview} or {@code human}, before its first committing statement ({@code save}, {@code ok},
 * {@code delete}, {@code action}, or a Java task's body; a {@code call} stops at its task's first one) or the first
 * hold met before it. It throws a {@link RunWaitsException} whose cursor each level it passes adds its place to
 * ({@link Resume}): the task levels, the lists and the index of the statement running in each, a {@code forEach}'s
 * iteration and a {@code call}, each with its hosts and frames as they are, so that {@link #resume} goes on at the
 * statement it stopped at (an {@code ask} or {@code find} at the next one, with the chosen code in its variable) and
 * never runs an earlier statement again. A {@code call} that waits leaves its conversations open. Nothing waits inside
 * an {@code onFailure}: a wait there fails it, as any refusal does.
 *
 * <p>Threading: one per run, on the thread of the request working on it, one request at a time (the run store's
 * lock).
 */
final class TaskInterpreter implements TaskStatementVisitor {
	/** The {@code onFailure} variable {@value}: the path of the step that failed. */
	static final String FAILED_STEP = "failedStep";
	/** The {@code onFailure} variable {@value}: the inner code of the failure. */
	static final String FAILURE_CODE = "failureCode";
	/** The {@code onFailure} variable {@value}: the inner message of the failure. */
	static final String FAILURE_MESSAGE = "failureMessage";
	/** The most rows of a {@code find} that are {@value DefaultTaskRunner#AMBIGUOUS}, listed as candidates. */
	static final int MAX_CANDIDATES = 20;
	/** The statement name of a Java task's body, in a step's path and detail. */
	static final String JAVA = "java";

	/**
	 * A task level of the run: the task, its module, how deep it is called, where its steps' paths start, its inputs
	 * and variables, the conversations open when it started, and whether its {@code onFailure} is running.
	 */
	static final class Frame {
		/** The task. */
		private final @Nonnull TaskEntry entry;
		/** How many {@code call}s deep the task is: 0 for the task the run was asked for. */
		private final int depth;
		/** What the paths of the task's steps start with: empty, or the {@code call} step's path. */
		private final @Nonnull String prefix;
		/** The task's inputs and variables by name. */
		private final Map<String, Object> variables = new LinkedHashMap<>();
		/** The keys of the conversations open when the task started, its caller's: never the task's current record. */
		private final @Nonnull Set<String> base;
		/** How many of the task's {@code onFailure}s are running: 0 or 1. */
		private int onFailureDepth = 0;

		/**
		 * Creates a task level.
		 *
		 * @param entry the task; never {@code null}
		 * @param depth how many {@code call}s deep it is
		 * @param prefix what its steps' paths start with; never {@code null}
		 * @param inputs its inputs, decoded, by name; never {@code null}
		 * @param base the keys of the conversations open when it starts, empty for the task the run was asked for;
		 * 			never {@code null}
		 */
		Frame(@Nonnull TaskEntry entry, int depth, @Nonnull String prefix, @Nonnull Map<String, Object> inputs, @Nonnull Set<String> base) {
			this.entry = entry;
			this.depth = depth;
			this.prefix = prefix;
			variables.putAll(inputs);
			this.base = base;
		}

		/**
		 * Returns the task's inputs and variables, such as its outputs.
		 *
		 * @return the variables by name, read-only; never {@code null}
		 */
		@Nonnull Map<String, Object> getVariables() {
			return Collections.unmodifiableMap(variables);
		}

		/**
		 * Returns the task.
		 *
		 * @return the task; never {@code null}
		 */
		@Nonnull TaskMetaData entryTask() {
			return entry.task();
		}

		/**
		 * Sets variables of the task, such as the outputs a Java task answers.
		 *
		 * @param values the variables by name; never {@code null}
		 */
		void putAll(@Nonnull Map<String, Object> values) {
			variables.putAll(values);
		}
	}

	/**
	 * What a waiting run waits for at the statement it stopped at.
	 */
	enum WaitKind {
		/**
		 * An {@code ask}, or a {@code find} with several candidates: the run's own question, after which the run goes on
		 * at the next statement with the chosen code in the statement's variable.
		 */
		ASK,
		/** A statement's call held for the person's confirmation: the statement runs again, its call confirmed. */
		HELD,
		/** A statement's call whose application code asked a question: the statement runs again, its call answered. */
		ASKED,
		/** The first committing statement of a run confirmed {@code preview} or {@code human}: the statement runs. */
		BOUNDARY
	}

	/**
	 * Why a run waits, and at which statement.
	 *
	 * @param kind what it waits for; never {@code null}
	 * @param step the path of the statement it stopped at; never {@code null}
	 * @param statement that statement's name; never {@code null}
	 * @param variable the variable an {@link WaitKind#ASK}'s chosen code goes into, else {@code null}
	 * @param title an {@link WaitKind#ASK}'s title, else {@code null}
	 * @param message an {@link WaitKind#ASK}'s message, else {@code null}
	 * @param options an {@link WaitKind#ASK}'s options, by code and label, else empty; never {@code null}
	 * @param call the call that waits, for {@link WaitKind#HELD} and {@link WaitKind#ASKED}, else {@code null}
	 */
	record Wait(@Nonnull WaitKind kind,
				@Nonnull String step,
				@Nonnull String statement,
				@Nullable String variable,
				@Nullable String title,
				@Nullable String message,
				@Nonnull List<AgentQuestion.Option> options,
				@Nullable CallWaitsException call) {
		/**
		 * Makes a wait that is not an {@link WaitKind#ASK}.
		 *
		 * @param kind what it waits for; never {@code null}
		 * @param step the path of the statement it stopped at; never {@code null}
		 * @param statement that statement's name; never {@code null}
		 * @param call the call that waits, or {@code null} for a boundary
		 * @return the wait; never {@code null}
		 */
		static @Nonnull Wait of(@Nonnull WaitKind kind, @Nonnull String step, @Nonnull String statement, @Nullable CallWaitsException call) {
			return new Wait(kind, step, statement, null, null, null, List.of(), call);
		}
	}

	/**
	 * A place a waiting run stands at: its cursor lists them from its root task level to the statement it stopped at.
	 */
	sealed interface Resume permits AtFrame, AtList, InLoop, InCall, AtJava {
		// the places
	}

	/**
	 * A task level, whose {@code onFailure} still runs should what goes on fail.
	 *
	 * @param level the task level; never {@code null}
	 */
	record AtFrame(@Nonnull Frame level) implements Resume {
		// a place
	}

	/**
	 * A statement of a list: the one the run stopped at, or one it stopped inside; the list goes on after it.
	 *
	 * @param host the host the list runs against; never {@code null}
	 * @param statements the list; never {@code null}
	 * @param listPath the list's path; never {@code null}
	 * @param index the statement's index in the list
	 */
	record AtList(@Nonnull Host host, @Nonnull List<TaskStatement> statements, @Nonnull String listPath, int index) implements Resume {
		// a place
	}

	/**
	 * A {@code forEach} as it runs: what it runs its body for, and how.
	 *
	 * @param host the host the {@code forEach} runs against; never {@code null}
	 * @param over what it iterates over, for a refusal; never {@code null}
	 * @param items every item it iterates over; never {@code null}
	 * @param itemName the name each item is given, or {@code null}
	 * @param max the most items it may take
	 * @param body its body; never {@code null}
	 * @param bodyPath its body's path; never {@code null}
	 */
	record Loop(@Nonnull Host host,
				@Nonnull String over,
				@Nonnull List<Object> items,
				@Nullable String itemName,
				int max,
				@Nonnull List<TaskStatement> body,
				@Nonnull String bodyPath) {
		// a loop
	}

	/**
	 * An iteration of a {@code forEach}: its body goes on, then the items after it.
	 *
	 * @param loop the {@code forEach}; never {@code null}
	 * @param iteration the index of the item whose body the run stopped in
	 */
	record InLoop(@Nonnull Loop loop, int iteration) implements Resume {
		// a place
	}

	/**
	 * A {@code call}: its task goes on, then its results are assigned and the conversations it left open cancelled.
	 *
	 * @param called the called task's level; never {@code null}
	 * @param before the keys of the conversations open before the call; never {@code null}
	 * @param callerHost the host of the {@code call}; never {@code null}
	 * @param step the {@code call}; never {@code null}
	 */
	record InCall(@Nonnull Frame called, @Nonnull Set<String> before, @Nonnull Host callerHost, @Nonnull TaskCallStatement step) implements Resume {
		// a place
	}

	/**
	 * A Java task's body, which a run confirmed {@code preview} or {@code human} stopped before.
	 *
	 * @param level the Java task's level; never {@code null}
	 */
	record AtJava(@Nonnull Frame level) implements Resume {
		// a place
	}

	/**
	 * A run that waits: why, and its cursor, to which each level the exception passes adds its place, outermost first.
	 */
	static final class RunWaitsException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = 6081446208823317010L;

		/** Why the run waits. */
		private final transient @Nonnull Wait wait;
		/** Where the run stands, outermost first. */
		private final transient @Nonnull Deque<Resume> cursor = new ArrayDeque<>();

		/**
		 * Creates the wait of a run.
		 *
		 * @param wait why it waits; never {@code null}
		 */
		RunWaitsException(@Nonnull Wait wait) {
			super(wait.kind() + " at " + wait.step(), null, false, false);
			this.wait = wait;
		}

		/**
		 * Returns why the run waits.
		 *
		 * @return the wait; never {@code null}
		 */
		@Nonnull Wait getWait() {
			return wait;
		}

		/**
		 * Returns where the run stands, for each level to add its place to as the exception passes it.
		 *
		 * @return the cursor, outermost first; never {@code null}
		 */
		@Nonnull Deque<Resume> getCursor() {
			return cursor;
		}
	}

	/**
	 * The task's {@link StatementHost}: what an {@code if}, {@code set} or {@code forEach} runs against. It evaluates in
	 * the names in scope (its frame's inputs and variables, then the names its item or {@code onFailure} defines,
	 * innermost last, which hide them) and the current view; sets a binding of the current view through the engine;
	 * snapshots a grid's rows by bizId; and runs a {@code forEach}'s body for an item against a new host that defines
	 * the loop's {@code var} as the item (a grid row's bizId, an input's item or a variable's element), without making
	 * anything current: a body over a grid's rows zooms into a row itself.
	 */
	final class Host implements StatementHost {
		/** The task level whose statements run against this host. */
		private final @Nonnull Frame level;
		/** The host this one's names are beside, or {@code null} for a task level's own. */
		private final @Nullable Host parent;
		/** The names this host defines: a {@code forEach} item's {@code var}, or {@code onFailure}'s. */
		private final @Nonnull Map<String, Object> names;

		/**
		 * Creates a host.
		 *
		 * @param level the task level; never {@code null}
		 * @param parent the host whose names it is beside, or {@code null}
		 * @param names the names it defines; never {@code null}
		 */
		Host(@Nonnull Frame level, @Nullable Host parent, @Nonnull Map<String, Object> names) {
			this.level = level;
			this.parent = parent;
			this.names = names;
		}

		/**
		 * Returns the names in scope: the task level's inputs and variables, then each host's names, innermost last.
		 *
		 * @return a new map; never {@code null}
		 */
		private @Nonnull Map<String, Object> scope() {
			Map<String, Object> result = (parent == null) ? new LinkedHashMap<>(level.variables) : parent.scope();
			result.putAll(names);
			return result;
		}

		/**
		 * Assigns a variable in the innermost scope that defines its name: a {@code forEach} item's or
		 * {@code onFailure}'s name when one of this host's or its parents' is that name, else the task level's.
		 *
		 * @param name the variable's name; never {@code null}
		 * @param value its value, or {@code null}
		 */
		void assign(@Nonnull String name, @Nullable Object value) {
			Host scope = this;
			while ((scope != null) && (! scope.names.containsKey(name))) {
				scope = scope.parent;
			}
			if (scope == null) {
				level.variables.put(name, value);
			}
			else {
				scope.names.put(name, value);
			}
		}

		/**
		 * {@inheritDoc}
		 *
		 * @throws ExpressionFailedException if the expression fails
		 */
		@Override
		public @Nullable Object evaluate(@Nonnull String expression) {
			Map<String, Object> view = Map.of();
			if ((expression.indexOf('{') >= 0) && (currentOrNull() != null)) {
				view = observation();
			}
			try {
				return TaskExpressions.evaluate(expression, scope(), view, valueTypes);
			}
			catch (RuntimeException e) {
				throw new ExpressionFailedException("The expression " + expression + " failed: " + e.getMessage(), null, null);
			}
		}

		/**
		 * Tests a condition, which must be true or false: a task fails loudly on any other value rather than taking it
		 * as false, as behaviour does.
		 *
		 * @throws ExpressionFailedException if the condition fails or is neither true nor false
		 */
		@Override
		public boolean test(@Nonnull String condition) {
			if (evaluate(condition) instanceof Boolean result) {
				return result.booleanValue();
			}
			throw new ExpressionFailedException("The condition " + condition + " is not true or false", null, null);
		}

		/**
		 * Sets a binding of the current view through the engine's guard ({@link TaskInterpreter#setValue}).
		 */
		@Override
		public void set(@Nonnull String binding, @Nullable Object value) {
			setValue(null, binding, value, null);
		}

		/**
		 * Returns the bizIds of the rows of a grid of the current view, read a page at a time
		 * ({@link TaskInterpreter#gridRows}): every row, up to one more than the loop may take.
		 */
		@Override
		public @Nonnull List<Object> snapshot(@Nonnull String binding) {
			return gridRows(binding, caller.getBudget().maxIterations() + 1).ids();
		}

		/**
		 * Returns a copy of the items of an input or variable in scope that a {@code forEach} iterates over.
		 *
		 * @param name the input's or variable's name; never {@code null}
		 * @return a new list, empty for one that is {@code null}; never {@code null}
		 * @throws ExpressionFailedException if it is not a list
		 */
		@Nonnull List<Object> items(@Nonnull String name) {
			Object value = scope().get(name);
			if (value == null) {
				return new ArrayList<>();
			}
			if (value instanceof List<?> list) {
				return new ArrayList<>(list);
			}
			throw new ExpressionFailedException("The forEach's " + name + " is not a list", null, null);
		}

		/**
		 * Runs a body for an item against a new host that defines {@code varName} as the item, beside this host's
		 * names; nothing is made current, so a body over a grid's rows zooms into a row itself.
		 */
		@Override
		public void forItem(@Nonnull Object item, @Nullable String varName, @Nonnull Consumer<StatementHost> body) {
			Map<String, Object> itemNames = new LinkedHashMap<>(2);
			if (varName != null) {
				itemNames.put(varName, item);
			}
			body.accept(new Host(level, this, itemNames));
		}
	}

	/** The run's caller. */
	private final @Nonnull TaskCaller caller;
	/** The user the run acts for, as the request working on the run has it. */
	private @Nonnull User user;
	/** The user's customer. */
	private @Nonnull Customer customer;
	/** How the run is confirmed: a {@code call}ed task may be confirmed no more strongly. */
	private @Nonnull TaskConfirm confirm = TaskConfirm.none;
	/** How the run stops before its first committing statement, or {@code null} once it passed it (or never does). */
	private @Nullable TaskConfirm boundary = null;
	/** How many {@code onFailure}s are running, at any level: nothing waits inside one. */
	private int cleanups = 0;
	/** Whether the next statement run is the one the run stopped at, run again, so not counted again. */
	private boolean rerun = false;
	/** The wait the run is resuming from, until its statement is reached. */
	private @Nullable Wait resuming = null;
	/** The code chosen for the wait being resumed from, or {@code null} for a decline or a confirmation. */
	private @Nullable String resumingCode = null;
	/** The keys of the conversations the statements work on, the current one first. */
	private final Deque<String> conversations = new ArrayDeque<>();
	/** The problems of each task called so far, by key: a callee is checked once a run, as it cannot change in one. */
	private final Map<String, List<TaskProblem>> calleeProblems = new HashMap<>();
	/** The run's types of its list and map values, so that an expression types each once. */
	private final TaskExpressionEvaluator.ValueTypes valueTypes = new TaskExpressionEvaluator.ValueTypes();
	/** The host the running statement runs against, which knows its task level. */
	private @Nullable Host host;
	/** The path of the step running. */
	private @Nonnull String path = "";
	/** The statement of the step running. */
	private @Nonnull String statement = "";

	/**
	 * Creates the interpreter of a run.
	 *
	 * @param caller the run's caller; never {@code null}
	 */
	TaskInterpreter(@Nonnull TaskCaller caller) {
		this.caller = caller;
		user = caller.getPrincipal().user();
		customer = user.getCustomer();
	}

	/**
	 * Sets how the run is confirmed, before it runs: a run confirmed {@code preview} or {@code human} stops before its
	 * first committing statement.
	 *
	 * @param runConfirm the confirm of the task the run was asked for; never {@code null}
	 */
	void confirmed(@Nonnull TaskConfirm runConfirm) {
		confirm = runConfirm;
		boundary = (runConfirm == TaskConfirm.none) ? null : runConfirm;
	}

	/**
	 * Returns the web id of the conversation the run's statements work on now: the latest one still open.
	 *
	 * @return the web id, or {@code null} for none open
	 */
	@Nullable String currentWebId() {
		for (String key : conversations) {
			String result = caller.webId(key);
			if (result != null) {
				return result;
			}
		}
		return null;
	}

	/**
	 * Runs a task level: its steps or its Java class, then, should a step fail, its {@code onFailure}, before the
	 * failure goes on.
	 *
	 * @param level the task level; never {@code null}
	 * @throws StepFailedException for a step that failed
	 * @throws ExpressionFailedException for an expression that failed
	 * @throws LimitReachedException for a limit of the budget reached, with no {@code onFailure}
	 * @throws TaskFailures.CleanupFailedException for a failure inside {@code onFailure}
	 * @throws RunWaitsException for a run that waits, its cursor starting at the level
	 */
	void run(@Nonnull Frame level) {
		run(level, null);
	}

	/**
	 * Resumes a run that waited, as the request working on it: the caller is bound to it already
	 * ({@link TaskCaller#resume}). An {@link WaitKind#ASK} goes on at the statement after it, with the chosen code in
	 * its variable, or fails at it for a decline, so that its task's {@code onFailure} runs; any other wait runs its
	 * statement again, the call that waited carrying the confirmation or answer ({@link TaskCaller#reply}) and a
	 * boundary passed.
	 *
	 * @param cursor where the run stands, as the wait's exception had it; never {@code null}, and used up
	 * @param wait why it waited; never {@code null}
	 * @param code the chosen option's or button's code, or {@code null} for a decline or a confirmation
	 * @throws StepFailedException as {@link #run(Frame)}
	 * @throws RunWaitsException for a run that waits again
	 */
	void resume(@Nonnull Deque<Resume> cursor, @Nonnull Wait wait, @Nullable String code) {
		user = caller.getPrincipal().user();
		customer = user.getCustomer();
		if (wait.kind() == WaitKind.BOUNDARY) {
			boundary = null;
		}
		resuming = wait;
		resumingCode = code;
		resumeNext(cursor);
	}

	/**
	 * Goes on from the next place of a cursor.
	 *
	 * @param cursor the places left; never {@code null} or empty
	 */
	private void resumeNext(@Nonnull Deque<Resume> cursor) {
		Resume at = cursor.removeFirst();
		if (at instanceof AtFrame frameAt) {
			run(frameAt.level(), cursor);
		}
		else if (at instanceof AtList listAt) {
			resumeList(listAt, cursor);
		}
		else if (at instanceof InLoop loopAt) {
			resumeLoop(loopAt, cursor);
		}
		else if (at instanceof InCall callAt) {
			call(callAt, cursor);
		}
		else {
			resuming = null;
			runJava(((AtJava) at).level());
		}
	}

	/**
	 * Runs a task level, or goes on in it, as {@link #run(Frame)}.
	 *
	 * @param level the task level; never {@code null}
	 * @param resume the places left inside the level, or {@code null} to run it from its start
	 */
	private void run(@Nonnull Frame level, @Nullable Deque<Resume> resume) {
		Host outerHost = host;
		try {
			TaskMetaData task = level.entry.task();
			try {
				TaskStatements steps = task.getSteps();
				if (resume != null) {
					resumeNext(resume);
				}
				else if (steps != null) {
					runFrom(new Host(level, null, Map.of()), steps.getStatements(), level.prefix + "steps", 0);
				}
				else {
					if (boundary != null) {
						RuntimeException stop = suspend(Wait.of(WaitKind.BOUNDARY, level.prefix + JAVA, JAVA, null));
						if (stop instanceof RunWaitsException waits) {
							waits.getCursor().addFirst(new AtJava(level));
						}
						throw stop;
					}
					runJava(level);
				}
			}
			catch (StepFailedException | ExpressionFailedException e) {
				TaskStatements onFailure = task.getOnFailure();
				if (onFailure != null) {
					runOnFailure(level, onFailure, e);
				}
				throw e;
			}
			catch (RunWaitsException e) {
				e.getCursor().addFirst(new AtFrame(level));
				throw e;
			}
		}
		finally {
			host = outerHost;
		}
	}

	/**
	 * Runs a task level's Java class.
	 *
	 * @param level the task level, whose task has a Java class; never {@code null}
	 */
	private void runJava(@Nonnull Frame level) {
		new JavaTasks(caller, user).run(level, level.prefix + JAVA);
	}

	/**
	 * Runs a task level's {@code onFailure} for a failure, with {@value #FAILED_STEP}, {@value #FAILURE_CODE} and
	 * {@value #FAILURE_MESSAGE} defined.
	 *
	 * @param level the task level; never {@code null}
	 * @param onFailure its {@code onFailure}; never {@code null}
	 * @param failure the step's or expression's failure; never {@code null}
	 * @throws TaskFailures.CleanupFailedException for a failure inside it
	 */
	private void runOnFailure(@Nonnull Frame level, @Nonnull TaskStatements onFailure, @Nonnull RuntimeException failure) {
		Map<String, Object> local = new LinkedHashMap<>(4);
		if (failure instanceof StepFailedException step) {
			local.put(FAILED_STEP, step.getStep());
			local.put(FAILURE_CODE, step.getCode());
		}
		else {
			local.put(FAILED_STEP, ((ExpressionFailedException) failure).getStep());
			local.put(FAILURE_CODE, DefaultTaskRunner.TASK_EXPRESSION);
		}
		local.put(FAILURE_MESSAGE, failure.getMessage());
		level.onFailureDepth++;
		cleanups++;
		try {
			runFrom(new Host(level, null, local), onFailure.getStatements(), level.prefix + "onFailure", 0);
		}
		catch (StepFailedException | ExpressionFailedException | LimitReachedException e) {
			throw new TaskFailures.CleanupFailedException(failure, e);
		}
		finally {
			cleanups--;
			level.onFailureDepth--;
		}
	}

	/**
	 * Runs statements in order against a host, from one of them; a statement that waits adds its place to the wait's
	 * cursor.
	 *
	 * @param against the host; never {@code null}
	 * @param statements the statements; never {@code null}
	 * @param listPath the path of the list they are, such as {@code steps[2].then}; never {@code null}
	 * @param from the index of the first statement to run
	 */
	private void runFrom(@Nonnull Host against, @Nonnull List<TaskStatement> statements, @Nonnull String listPath, int from) {
		for (int i = from, l = statements.size(); i < l; i++) {
			try {
				runOne(against, statements.get(i), listPath + '[' + i + ']', null);
			}
			catch (RunWaitsException e) {
				e.getCursor().addFirst(new AtList(against, statements, listPath, i));
				throw e;
			}
		}
	}

	/**
	 * Goes on in a list from the statement a run stopped at or inside: at the statement itself when the run stopped at
	 * it ({@link #leaf}), else inside it; then the statements after it.
	 *
	 * @param at the place; never {@code null}
	 * @param cursor the places left inside the statement, empty when the run stopped at it; never {@code null}
	 */
	private void resumeList(@Nonnull AtList at, @Nonnull Deque<Resume> cursor) {
		Host against = at.host();
		List<TaskStatement> statements = at.statements();
		int index = at.index();
		String listPath = at.listPath();
		TaskStatement step = statements.get(index);
		String stepPath = listPath + '[' + index + ']';
		try {
			if (cursor.isEmpty()) {
				leaf(against, step, stepPath);
			}
			else {
				runOne(against, step, stepPath, cursor);
			}
		}
		catch (RunWaitsException e) {
			e.getCursor().addFirst(at);
			throw e;
		}
		runFrom(against, statements, listPath, index + 1);
	}

	/**
	 * Goes on at the statement a run stopped at: for an {@link WaitKind#ASK}, assigns the chosen code to its variable
	 * (the statement is done), or fails at it for a decline; for any other wait, runs it again, not counted again, the
	 * call that waited carrying the confirmation or answer with the arguments it was asked for.
	 *
	 * @param against the statement's host; never {@code null}
	 * @param step the statement; never {@code null}
	 * @param stepPath its path; never {@code null}
	 * @throws StepFailedException {@value TaskCaller#DECLINED} for a declined {@link WaitKind#ASK}
	 */
	private void leaf(@Nonnull Host against, @Nonnull TaskStatement step, @Nonnull String stepPath) {
		Wait wait = Objects.requireNonNull(resuming, "The wait resumed from");
		String code = resumingCode;
		resuming = null;
		resumingCode = null;
		if (wait.kind() == WaitKind.ASK) {
			if (code == null) {
				throw new StepFailedException(TaskCaller.DECLINED,
												"The question was declined, so the run fails here and its onFailure runs",
												null,
												stepPath,
												wait.statement());
			}
			against.assign(Objects.requireNonNull(wait.variable(), "An ask's variable"), code);
			return;
		}
		CallWaitsException call = wait.call();
		if (call != null) {
			AgentAnswer answer = call.getAnswer();
			AgentConfirmation confirmation = answer.confirmation();
			String innerId = (confirmation != null) ?
								confirmation.id() :
								Objects.requireNonNull(answer.question(), "The question of a call that asked").id();
			caller.reply(new Reply(innerId, call.getTool(), confirmation == null, code, call.getWire()));
		}
		rerun = true;
		runOne(against, step, stepPath, null);
	}

	/**
	 * Returns the exception that stops the run for a wait: a {@link RunWaitsException}, or, inside an
	 * {@code onFailure}, where nothing waits, the step's failure: a call's refusal (its ids left out), or
	 * {@value AgentRefusal#UNSUPPORTED} for an {@code ask} or a committing statement before the run is confirmed.
	 *
	 * @param wait why the run would wait; never {@code null}
	 * @return the exception to throw; never {@code null}
	 */
	private @Nonnull RuntimeException suspend(@Nonnull Wait wait) {
		if (cleanups == 0) {
			return new RunWaitsException(wait);
		}
		String step = wait.step();
		String waitStatement = wait.statement();
		CallWaitsException call = wait.call();
		if (call != null) {
			CallRefusedException refused = call.refused();
			return new StepFailedException(refused.getCode(), String.valueOf(refused.getMessage()), refused.getDetail(), step, waitStatement);
		}
		return new StepFailedException(AgentRefusal.UNSUPPORTED,
										(wait.kind() == WaitKind.ASK) ?
											"An onFailure cannot ask" :
											"An onFailure cannot commit before the run is confirmed",
										null,
										step,
										waitStatement);
	}

	/**
	 * Indicates whether a statement commits: the statements a run confirmed {@code preview} or {@code human} stops
	 * before.
	 *
	 * @param step the statement; never {@code null}
	 * @return {@code true} for {@code save}, {@code ok}, {@code delete} and {@code action}
	 */
	private static boolean commits(@Nonnull TaskStatement step) {
		return (step instanceof TaskSaveStatement) ||
				(step instanceof TaskOkStatement) ||
				(step instanceof TaskDeleteStatement) ||
				(step instanceof TaskActionStatement);
	}

	/**
	 * Runs one statement of a list against the host {@link StatementHost#runIf} or {@link StatementHost#runForEach}
	 * gives it, its path being its place in the list.
	 *
	 * @param against the host; a {@link Host}, as only this interpreter's hosts run statements; never {@code null}
	 * @param step the statement; never {@code null}
	 * @param statements the list it is in; never {@code null}
	 * @param listPath the path of the list; never {@code null}
	 */
	private void runListed(@Nonnull StatementHost against,
							@Nonnull TaskStatement step,
							@Nonnull List<TaskStatement> statements,
							@Nonnull String listPath) {
		int index = 0;
		while (statements.get(index) != step) {
			index++;
		}
		Host listHost = (Host) against;
		try {
			runOne(listHost, step, listPath + '[' + index + ']', null);
		}
		catch (RunWaitsException e) {
			e.getCursor().addFirst(new AtList(listHost, statements, listPath, index));
			throw e;
		}
	}

	/**
	 * Runs one statement as a step against a host, counted against the run's statements and time first (unless it is
	 * the one a run stopped at, run again): its engine calls, a refusal of which fails the step. A run confirmed
	 * {@code preview} or {@code human} stops before its first committing statement, or at the first hold before it,
	 * so that the person or the agent sees the run before anything it does is committed or held for them; a view's
	 * confirmation text is asked only by a committing statement, so none is met before it.
	 *
	 * @param against the host; never {@code null}
	 * @param step the statement; never {@code null}
	 * @param stepPath the step's path; never {@code null}
	 * @param resume the places left inside the statement, to go on inside it, or {@code null} to run it
	 * @throws LimitReachedException if the run has executed its most statements or taken its most time
	 * @throws RunWaitsException if the run waits at or inside the statement
	 */
	private void runOne(@Nonnull Host against, @Nonnull TaskStatement step, @Nonnull String stepPath, @Nullable Deque<Resume> resume) {
		countStatement(resume);
		String outerPath = path;
		String outerStatement = statement;
		Host outerHost = host;
		path = stepPath;
		statement = statementName(step);
		host = against;
		try {
			if (resume != null) {
				resumeNext(resume);
			}
			else if ((boundary != null) && commits(step)) {
				throw suspend(Wait.of(WaitKind.BOUNDARY, stepPath, statement, null));
			}
			else {
				step.accept(this);
			}
		}
		catch (CallWaitsException e) {
			throw callWaits(e, stepPath);
		}
		catch (CallRefusedException e) {
			throw new StepFailedException(e.getCode(), e.getMessage(), e.getDetail(), stepPath, statement);
		}
		catch (ExpressionFailedException e) {
			if (e.getStep() != null) {
				throw e;
			}
			throw new ExpressionFailedException(e.getMessage(), stepPath, statement);
		}
		finally {
			path = outerPath;
			statement = outerStatement;
			host = outerHost;
		}
	}

	/**
	 * Counts a statement against the run's statements and time before it runs, unless it is the one a run stopped at,
	 * run again, or one the run goes on inside.
	 *
	 * @param resume the places left inside the statement, or {@code null} to run it
	 * @throws LimitReachedException if the run has executed its most statements or taken its most time
	 */
	private void countStatement(@Nullable Deque<Resume> resume) {
		if (rerun) {
			rerun = false;
		}
		else if (resume == null) {
			caller.statement();
		}
	}

	/**
	 * Returns the exception that stops the run for a call that waits: at the run's boundary for a hold met before its
	 * first committing statement, else held or asked ({@link #suspend}).
	 *
	 * @param e the call's wait; never {@code null}
	 * @param stepPath the step's path; never {@code null}
	 * @return the exception to throw; never {@code null}
	 */
	private @Nonnull RuntimeException callWaits(@Nonnull CallWaitsException e, @Nonnull String stepPath) {
		boolean held = e.getAnswer().confirmation() != null;
		if (held && (boundary != null)) {
			return suspend(Wait.of(WaitKind.BOUNDARY, stepPath, statement, null));
		}
		return suspend(Wait.of(held ? WaitKind.HELD : WaitKind.ASKED, stepPath, statement, e));
	}

	/**
	 * Returns the element name of a statement, as the task file writes it: its class's name without {@code Task} and
	 * {@code Statement}, starting in lower case.
	 *
	 * @param step the statement; never {@code null}
	 * @return the name, such as {@code zoomIn}; never {@code null}
	 */
	static @Nonnull String statementName(@Nonnull TaskStatement step) {
		String name = step.getClass().getSimpleName();
		if (name.startsWith("Task")) {
			name = name.substring(4);
		}
		if (name.endsWith("Statement")) {
			name = name.substring(0, name.length() - 9);
		}
		return Character.toLowerCase(name.charAt(0)) + name.substring(1);
	}

	/**
	 * Returns the host the running statement runs against.
	 *
	 * @return the host; never {@code null}
	 * @throws IllegalStateException if no statement is running
	 */
	private @Nonnull Host host() {
		Host result = host;
		if (result == null) {
			throw new IllegalStateException("No statement is running");
		}
		return result;
	}

	/**
	 * Returns the task level running.
	 *
	 * @return the level; never {@code null}
	 * @throws IllegalStateException if no statement is running
	 */
	private @Nonnull Frame frame() {
		return host().level;
	}

	/**
	 * Returns the key of the running task level's current conversation, popping any that ended: none when the top one
	 * open is one of the level's base, its caller's.
	 *
	 * @return the key, or {@code null} if the level has no conversation open
	 */
	private @Nullable String currentOrNull() {
		String result = conversations.peekFirst();
		while ((result != null) && (! caller.isOpen(result))) {
			conversations.removeFirst();
			result = conversations.peekFirst();
		}
		return ((result == null) || frame().base.contains(result)) ? null : result;
	}

	/**
	 * Returns the key of the current conversation.
	 *
	 * @return the key; never {@code null}
	 * @throws StepFailedException {@value AgentRefusal#BAD_REQUEST} if no record is open
	 */
	private @Nonnull String current() {
		String result = currentOrNull();
		if (result == null) {
			throw new StepFailedException(AgentRefusal.BAD_REQUEST, "No record is open at this step", null, path, statement);
		}
		return result;
	}

	/**
	 * Returns new arguments naming the current conversation's latest web id.
	 *
	 * @return the arguments; never {@code null}
	 */
	private @Nonnull Map<String, Object> onCurrent() {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.CONVERSATION_KEY, caller.webId(current()));
		return result;
	}

	/**
	 * Returns the current conversation's latest observation, observing it again if a call answered none since it
	 * changed.
	 *
	 * @return the observation; never {@code null}
	 */
	private @Nonnull Map<String, Object> observation() {
		String key = current();
		Map<String, Object> result = caller.observation(key);
		if (result == null) {
			result = converse(AgentToolNames.OBSERVE, onCurrent());
		}
		return result;
	}

	/**
	 * Makes an engine call on the current conversation, and follows a conversation it opened.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @return the result; never {@code null}
	 */
	private @Nonnull Map<String, Object> converse(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		Map<String, Object> result = caller.step(tool, arguments);
		if (result.containsKey(AgentToolNames.OPENED_FROM_KEY) && (result.get(AgentToolNames.CONVERSATION_KEY) instanceof String webId)) {
			conversations.addFirst(AgentConversations.key(webId));
		}
		return result;
	}

	/**
	 * Evaluates an expression against the names in scope of the running statement's host and the current view.
	 *
	 * @param expression the expression; never {@code null}
	 * @return its value, or {@code null}
	 * @throws ExpressionFailedException if it fails
	 */
	private @Nullable Object evaluate(@Nonnull String expression) {
		return host().evaluate(expression);
	}

	/**
	 * Evaluates an expression whose value must be text, such as a bizId or a search.
	 *
	 * @param expression the expression, or {@code null}
	 * @return its value as text, or {@code null} for no expression or a {@code null} value
	 * @throws ExpressionFailedException if it fails, or its value is not text
	 */
	private @Nullable String text(@Nullable String expression) {
		if (expression == null) {
			return null;
		}
		Object value = evaluate(expression);
		if ((value == null) || (value instanceof String)) {
			return (String) value;
		}
		throw new ExpressionFailedException("The expression " + expression + " is not text", null, null);
	}

	/**
	 * Opens a record in a new conversation, which becomes the current one.
	 *
	 * @param module the module, or {@code null} for the task's
	 * @param document the document; never {@code null}
	 * @param bizId the record's bizId, or {@code null} for a new record
	 */
	private void open(@Nullable String module, @Nonnull String document, @Nullable String bizId) {
		Map<String, Object> arguments = new LinkedHashMap<>(4);
		arguments.put(AgentToolNames.MODULE_KEY, (module == null) ? frame().entry.module() : module);
		arguments.put(AgentToolNames.DOCUMENT_KEY, document);
		if (bizId != null) {
			arguments.put(Bean.DOCUMENT_ID, bizId);
		}
		Map<String, Object> result = caller.step(AgentToolNames.OPEN, arguments);
		conversations.addFirst(AgentConversations.key((String) result.get(AgentToolNames.CONVERSATION_KEY)));
	}

	@Override
	public void visit(@Nonnull TaskNewStatement step) {
		open(step.getModule(), step.getDocument(), null);
	}

	@Override
	public void visit(@Nonnull TaskOpenStatement step) {
		String bizId = text(step.getBizId());
		if (bizId == null) {
			throw new ExpressionFailedException("The bizId " + step.getBizId() + " is null", null, null);
		}
		open(step.getModule(), step.getDocument(), bizId);
	}

	@Override
	public void visit(@Nonnull TaskZoomInStatement step) {
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, step.getBinding());
		putIfNotNull(arguments, AgentToolNames.ROW_KEY, text(step.getRow()));
		converse(AgentToolNames.ZOOM_IN, arguments);
	}

	@Override
	public void visit(@Nonnull TaskZoomOutStatement step) {
		converse(AgentToolNames.ZOOM_OUT, onCurrent());
	}

	@Override
	public void visit(@Nonnull TaskOkStatement step) {
		converse(AgentToolNames.OK, confirmed(step.getConfirmed()));
	}

	@Override
	public void visit(@Nonnull TaskSaveStatement step) {
		converse(AgentToolNames.SAVE, confirmed(step.getConfirmed()));
	}

	@Override
	public void visit(@Nonnull TaskDeleteStatement step) {
		converse(AgentToolNames.DELETE, confirmed(step.getConfirmed()));
	}

	/**
	 * Cancels the current record; in an {@code onFailure} with no record open, does nothing, so that cleanup is safe
	 * from any point of failure (the run cancels what is left open when it ends).
	 */
	@Override
	public void visit(@Nonnull TaskCancelStatement step) {
		if ((frame().onFailureDepth > 0) && (currentOrNull() == null)) {
			return;
		}
		converse(AgentToolNames.CANCEL, onCurrent());
	}

	/**
	 * Returns the arguments on the current conversation, with {@code confirmed} when the step says.
	 *
	 * @param confirmed the step's {@code confirmed}, or {@code null}
	 * @return the arguments; never {@code null}
	 */
	private @Nonnull Map<String, Object> confirmed(@Nullable Boolean confirmed) {
		Map<String, Object> result = onCurrent();
		putIfNotNull(result, AgentToolNames.CONFIRMED_KEY, confirmed);
		return result;
	}

	@Override
	public void visit(@Nonnull TaskAddStatement step) {
		String binding = step.getBinding();
		String variable = step.getVariable();
		Set<String> before = null;
		if (variable != null) {
			Map<String, Object> grid = grid(observation(), binding);
			if ((grid != null) && Boolean.TRUE.equals(grid.get(AgentToolNames.INLINE_KEY))) {
				before = rowIds(grid);
			}
		}
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		Map<String, Object> result = converse(AgentToolNames.ADD, arguments);
		if (variable != null) {
			String added;
			if (before == null) {
				added = (String) result.get(Bean.DOCUMENT_ID);
			}
			else {
				added = addedRow(binding, before, result);
			}
			host().assign(variable, added);
		}
	}

	/**
	 * Returns the bizId of the row an {@code add} to an inline grid made: the one row its answer shows that was not
	 * there before, or, when the view shows a page of the rows and the new row is beyond it, the grid's last row.
	 *
	 * @param binding the grid's binding; never {@code null}
	 * @param before the bizIds of the rows the view showed before the add; never {@code null}
	 * @param result the add's answer; never {@code null}
	 * @return the new row's bizId; never {@code null}
	 * @throws StepFailedException {@value AgentRefusal#UNSUPPORTED} if there is not exactly one new row
	 */
	private @Nonnull String addedRow(@Nonnull String binding, @Nonnull Set<String> before, @Nonnull Map<String, Object> result) {
		Map<String, Object> grid = grid(result, binding);
		Set<String> after = (grid == null) ? Set.of() : rowIds(grid);
		Set<String> made = new HashSet<>(after);
		made.removeAll(before);
		if (made.isEmpty() && (grid != null) && (grid.get(AgentToolNames.TOTAL_KEY) instanceof Number total) && (total.intValue() > after.size())) {
			// the view shows a page of the rows, and the new row is the last, beyond it
			made = lastRow(binding, total.intValue());
			made.removeAll(before);
		}
		if (made.size() != 1) {
			throw new StepFailedException(AgentRefusal.UNSUPPORTED,
											"The row added to " + binding + " is not among the rows the view shows",
											null,
											path,
											statement);
		}
		return made.iterator().next();
	}

	/**
	 * Returns the bizId of the last row of a grid of the current view, read with {@value AgentToolNames#ROWS}.
	 *
	 * @param binding the grid's binding; never {@code null}
	 * @param total how many rows the grid has; more than 0
	 * @return the last row's bizId, or none if the grid answers no row there; never {@code null}
	 */
	private @Nonnull Set<String> lastRow(@Nonnull String binding, int total) {
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.OFFSET_KEY, Integer.valueOf(total - 1));
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(1));
		Map<String, Object> page = grid(converse(AgentToolNames.ROWS, arguments), binding);
		return (page == null) ? new HashSet<>() : new HashSet<>(rowIds(page));
	}

	/**
	 * Returns the grid of an observation with a binding, or a list grid with a name.
	 *
	 * @param observation the observation; never {@code null}
	 * @param binding the binding or name; never {@code null}
	 * @return the grid's entry, or {@code null} if the observation shows none
	 */
	@SuppressWarnings("unchecked")
	static @Nullable Map<String, Object> grid(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
		if (observation.get(AgentToolNames.GRIDS_KEY) instanceof List<?> grids) {
			for (Object grid : grids) {
				if ((grid instanceof Map<?, ?> entry) &&
						(binding.equals(entry.get(AgentToolNames.BINDING_KEY)) || binding.equals(entry.get(AgentToolNames.NAME_KEY)))) {
					return (Map<String, Object>) entry;
				}
			}
		}
		return null;
	}

	/**
	 * Returns the bizIds of the rows a grid's entry shows.
	 *
	 * @param grid the grid's entry; never {@code null}
	 * @return the bizIds, in order; never {@code null}
	 */
	static @Nonnull Set<String> rowIds(@Nonnull Map<String, Object> grid) {
		Set<String> result = new LinkedHashSet<>();
		if (grid.get(AgentToolNames.ROWS_KEY) instanceof List<?> rows) {
			for (Object row : rows) {
				if ((row instanceof Map<?, ?> entry) && (entry.get(Bean.DOCUMENT_ID) instanceof String bizId)) {
					result.add(bizId);
				}
			}
		}
		return result;
	}

	@Override
	public void visit(@Nonnull TaskRemoveStatement step) {
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, step.getBinding());
		putIfNotNull(arguments, AgentToolNames.ROW_KEY, text(step.getRow()));
		converse(AgentToolNames.REMOVE, arguments);
	}

	@Override
	public void visit(@Nonnull TaskSelectStatement step) {
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, step.getBinding());
		putIfNotNull(arguments, AgentToolNames.ROW_KEY, text(step.getRow()));
		converse(AgentToolNames.SELECT, arguments);
	}

	@Override
	public void visit(@Nonnull TaskSetStatement step) {
		Host current = host();
		String grid = step.getGrid();
		if (grid == null) {
			current.set(step.getBinding(), current.evaluate(step.getExpression()));
		}
		else {
			Object value = current.evaluate(step.getExpression());
			setValue(grid, step.getBinding(), value, text(step.getRow()));
		}
	}

	/**
	 * Sets a binding of the current view, or a cell of an inline grid's row, to a value: by the engine's
	 * {@value AgentToolNames#ATTACH} for a file given to a content binding, else by {@value AgentToolNames#SET} with
	 * the value as its attribute's type takes it on the wire.
	 *
	 * @param grid the inline grid's binding for a cell, or {@code null}
	 * @param binding the binding, of the view's document or the grid's rows; never {@code null}
	 * @param value the value, or {@code null}
	 * @param row the row's bizId for a cell, or {@code null}
	 */
	private void setValue(@Nullable String grid, @Nonnull String binding, @Nullable Object value, @Nullable String row) {
		Attribute attribute = target(observation(), (grid == null) ? binding : grid + '.' + binding);
		AttributeType type = (attribute == null) ? null : attribute.getAttributeType();
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		if ((type != null) && AgentValues.isContent(type) && (value instanceof Map<?, ?> file)) {
			arguments.put(AgentContent.FILE_NAME_KEY, file.get(AgentContent.FILE_NAME_KEY));
			arguments.put(AgentContent.CONTENT_TYPE_KEY, file.get(AgentContent.CONTENT_TYPE_KEY));
			arguments.put(AgentToolNames.BASE64_KEY, file.get(AgentToolNames.BASE64_KEY));
			converse(AgentToolNames.ATTACH, arguments);
			return;
		}
		arguments.put(AgentToolNames.VALUE_KEY, (type == null) ? DefaultTaskRunner.wire(value) : DefaultTaskRunner.wire(type, value));
		putIfNotNull(arguments, AgentToolNames.GRID_KEY, grid);
		putIfNotNull(arguments, AgentToolNames.ROW_KEY, row);
		converse(AgentToolNames.SET, arguments);
	}

	/**
	 * Returns the attribute a binding of the current view names, to type a value for it.
	 *
	 * @param observation the current view's observation; never {@code null}
	 * @param binding the binding from the view's document; never {@code null}
	 * @return the attribute, or {@code null} for one the metadata does not name (which the engine refuses)
	 */
	private @Nullable Attribute target(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
		TargetMetaData metaData = metaData(observation, binding);
		return (metaData == null) ? null : metaData.getAttribute();
	}

	/**
	 * Returns what a binding of the current view names.
	 *
	 * @param observation the current view's observation; never {@code null}
	 * @param binding the binding from the view's document; never {@code null}
	 * @return the binding's metadata, whose attribute is {@code null} for an implicit attribute; or {@code null} when
	 * 			the observation names no document the customer has, or the binding is not one of it
	 */
	private @Nullable TargetMetaData metaData(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
		Object moduleName = observation.get(AgentToolNames.MODULE_KEY);
		Object documentName = observation.get(AgentToolNames.DOCUMENT_KEY);
		if ((! (moduleName instanceof String module)) || (! (documentName instanceof String document))) {
			return null;
		}
		Document target = FileTaskCatalogue.document(customer, module, document);
		if (target == null) {
			return null;
		}
		try {
			return Binder.getMetaDataForBinding(customer, customer.getModule(target.getOwningModuleName()), target, binding);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// not a binding of the document: the engine refuses it
			return null;
		}
	}

	/**
	 * Reads a binding of the current view into a variable, of its attribute's type: a date, time, date-time, timestamp
	 * or geometry on the wire is decoded to its Skyve type, as the validator types the variable; an implicit attribute's
	 * value is text, as it is.
	 *
	 * @throws IllegalStateException if the binding the engine answered cannot be resolved on the view's document, so
	 * 			its value cannot be typed
	 */
	@Override
	public void visit(@Nonnull TaskGetStatement step) {
		String binding = step.getBinding();
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		Map<String, Object> result = converse(AgentToolNames.GET, arguments);
		Object value = result.get(AgentToolNames.VALUE_KEY);
		TargetMetaData metaData = metaData(result, binding);
		if (metaData == null) {
			throw new IllegalStateException("The engine answered get " + binding + ", which does not resolve on the view's document, so its value cannot be typed");
		}
		Attribute attribute = metaData.getAttribute();
		host().assign(step.getVariable(), (attribute == null) ? value : TaskValues.decode(attribute.getAttributeType(), value));
	}

	@Override
	public void visit(@Nonnull TaskFindStatement step) {
		String binding = step.getBinding();
		Map<String, Object> result;
		if (binding != null) {
			Map<String, Object> arguments = onCurrent();
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			putIfNotNull(arguments, AgentToolNames.TEXT_KEY, text(step.getSearch()));
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(MAX_CANDIDATES + 1));
			result = converse(AgentToolNames.FIND, arguments);
		}
		else {
			Map<String, Object> arguments = new LinkedHashMap<>(8);
			String module = step.getModule();
			arguments.put(AgentToolNames.MODULE_KEY, (module == null) ? frame().entry.module() : module);
			String query = step.getQuery();
			if (query != null) {
				arguments.put(AgentToolNames.QUERY_KEY, query);
			}
			else {
				arguments.put(AgentToolNames.DOCUMENT_KEY, step.getDocument());
			}
			List<TaskWhere> where = step.getWhere();
			if (! where.isEmpty()) {
				List<Map<String, Object>> filter = new ArrayList<>(where.size());
				for (TaskWhere term : where) {
					filter.add(term(term));
				}
				arguments.put(AgentToolNames.FILTER_KEY, filter);
			}
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(MAX_CANDIDATES + 1));
			result = caller.step(AgentToolNames.QUERY, arguments);
		}
		String variable = step.getVariable();
		host().assign(variable, found(result, variable));
	}

	/**
	 * Returns a filter term of the {@value AgentToolNames#QUERY} tool for a {@code where}. Each value, the
	 * {@code expression} attribute or a {@code <value>}, is evaluated (bounded, in the task mode) or taken as its plain
	 * text, and put on the wire; {@code in} sends them as a list, and the other operators send their one value
	 * ({@link #wireValue}).
	 *
	 * @param where the term; never {@code null}
	 * @return the term: its binding, operator and wire value (none for {@code null} and {@code notNull}); never
	 * 			{@code null}
	 */
	private @Nonnull Map<String, Object> term(@Nonnull TaskWhere where) {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentToolNames.BINDING_KEY, where.getColumn());
		TaskWhereOperator op = where.getOp();
		result.put(AgentToolNames.OP_KEY, op.code());
		if ((op == TaskWhereOperator.NULL) || (op == TaskWhereOperator.NOT_NULL)) {
			return result;
		}
		List<Object> wire = new ArrayList<>();
		String expression = where.getExpression();
		if (expression != null) {
			wire.add(DefaultTaskRunner.wire(evaluate(expression)));
		}
		for (TaskWhereValue value : where.getValues()) {
			String valueExpression = value.getExpression();
			wire.add((valueExpression == null) ? value.getText() : DefaultTaskRunner.wire(evaluate(valueExpression)));
		}
		result.put(AgentToolNames.VALUE_KEY, wireValue(op, wire));
		return result;
	}

	/**
	 * Returns the wire value of a {@code where} that takes values: {@code in} sends its values as a list, and any other
	 * operator its one value.
	 *
	 * @param op the operator, neither {@code null} nor {@code notNull}; never {@code null}
	 * @param wire the values, on the wire; never {@code null}
	 * @return the list, or the one value
	 * @throws IllegalStateException if an operator but {@code in} has other than one value, which the validator refuses,
	 * 			so the task was not validated
	 */
	static @Nullable Object wireValue(@Nonnull TaskWhereOperator op, @Nonnull List<Object> wire) {
		if (op == TaskWhereOperator.IN) {
			return wire;
		}
		int size = wire.size();
		if (size != 1) {
			throw new IllegalStateException(op.code() + " takes one value, not " + size + ", which the validator refuses, so the task was not validated");
		}
		return wire.get(0);
	}

	/**
	 * Returns the bizId of the one record a {@code find} found; for 2 to {@value #MAX_CANDIDATES}, the run asks which
	 * ({@link WaitKind#ASK}: the candidates' bizIds as codes, their descriptions as labels), and goes on after the
	 * {@code find} with the chosen bizId in its variable.
	 *
	 * @param result the {@value AgentToolNames#FIND} or {@value AgentToolNames#QUERY} result; never {@code null}
	 * @param variable the {@code find}'s variable; never {@code null}
	 * @return the bizId; never {@code null}
	 * @throws StepFailedException {@value DefaultTaskRunner#NO_MATCH} for none, {@value DefaultTaskRunner#TOO_MANY} for
	 * 			more than {@value #MAX_CANDIDATES}; inside an {@code onFailure}, which cannot ask,
	 * 			{@value DefaultTaskRunner#AMBIGUOUS} with the candidates for 2 to {@value #MAX_CANDIDATES}
	 * @throws RunWaitsException for 2 to {@value #MAX_CANDIDATES}
	 */
	private @Nonnull String found(@Nonnull Map<String, Object> result, @Nonnull String variable) {
		List<?> rows = (result.get(AgentToolNames.ROWS_KEY) instanceof List<?> list) ? list : List.of();
		int total = (result.get(AgentToolNames.TOTAL_ROWS_KEY) instanceof Number number) ? number.intValue() : rows.size();
		if (total == 0) {
			throw new StepFailedException(DefaultTaskRunner.NO_MATCH, "Nothing matched", null, path, statement);
		}
		if (total > MAX_CANDIDATES) {
			throw new StepFailedException(DefaultTaskRunner.TOO_MANY, total + " records matched; at most " + MAX_CANDIDATES + " can be chosen from", null, path, statement);
		}
		if (total > 1) {
			List<Map<String, Object>> candidates = candidates(rows);
			if (cleanups > 0) {
				Map<String, Object> detail = new LinkedHashMap<>(2);
				detail.put(DefaultTaskRunner.CANDIDATES_KEY, candidates);
				throw new StepFailedException(DefaultTaskRunner.AMBIGUOUS, total + " records matched", detail, path, statement);
			}
			throw suspend(new Wait(WaitKind.ASK, path, statement, variable, frame().entry.title(), total + " records matched: choose one", options(candidates), null));
		}
		Object row = rows.isEmpty() ? null : rows.get(0);
		if ((row instanceof Map<?, ?> entry) && (entry.get(Bean.DOCUMENT_ID) instanceof String bizId)) {
			return bizId;
		}
		throw new IllegalStateException("The record found has no bizId");
	}

	/**
	 * Returns the options of an ambiguous {@code find}'s question: each candidate's bizId as the code and its
	 * description as the label (its bizId when it has none). Candidates that share a description are told apart by
	 * their place among those that share it, such as {@code Fares (2)}, skipping a number whose label is already taken
	 * (another candidate's own description, say), so that the person is never shown two choices alike.
	 *
	 * @param candidates the candidates ({@link #candidates}); never {@code null}
	 * @return the options, in the candidates' order; never {@code null}
	 */
	static @Nonnull List<AgentQuestion.Option> options(@Nonnull List<Map<String, Object>> candidates) {
		int size = candidates.size();
		List<String> codes = new ArrayList<>(size);
		List<String> labels = new ArrayList<>(size);
		for (Map<String, Object> candidate : candidates) {
			String code = String.valueOf(candidate.get(Bean.DOCUMENT_ID));
			Object description = candidate.get(AgentToolNames.DESCRIPTION_KEY);
			codes.add(code);
			labels.add((description == null) ? code : description.toString());
		}
		// every label shown, so that a suffix never repeats a description or another suffix
		Set<String> taken = new HashSet<>(labels);
		Map<String, Integer> places = new HashMap<>();
		List<AgentQuestion.Option> result = new ArrayList<>(size);
		for (int i = 0; i < size; i++) {
			String label = labels.get(i);
			if (Collections.frequency(labels, label) > 1) {
				int place = places.getOrDefault(label, Integer.valueOf(0)).intValue();
				String suffixed;
				do {
					place++;
					suffixed = label + " (" + place + ')';
				}
				while (! taken.add(suffixed));
				places.put(label, Integer.valueOf(place));
				label = suffixed;
			}
			result.add(new AgentQuestion.Option(codes.get(i), label));
		}
		return result;
	}

	/**
	 * Returns the candidates of an ambiguous {@code find}: each row's bizId and its description (its bizKey when the
	 * row has no description).
	 *
	 * @param rows the rows the engine answered; never {@code null}
	 * @return the candidates; never {@code null}
	 */
	private static @Nonnull List<Map<String, Object>> candidates(@Nonnull List<?> rows) {
		List<Map<String, Object>> result = new ArrayList<>(rows.size());
		for (Object row : rows) {
			if (row instanceof Map<?, ?> entry) {
				Map<String, Object> candidate = new LinkedHashMap<>(4);
				candidate.put(Bean.DOCUMENT_ID, entry.get(Bean.DOCUMENT_ID));
				Object description = entry.get(AgentToolNames.DESCRIPTION_KEY);
				putIfNotNull(candidate, AgentToolNames.DESCRIPTION_KEY, (description == null) ? entry.get(Bean.BIZ_KEY) : description);
				result.add(candidate);
			}
		}
		return result;
	}

	/**
	 * Asks the run's own question ({@link WaitKind#ASK}): its options, its title (the task's when it has none) and its
	 * message, evaluated; the run goes on after it with the chosen code in its variable.
	 *
	 * @throws RunWaitsException always, outside an {@code onFailure}
	 */
	@Override
	public void visit(@Nonnull TaskAskStatement step) {
		Object message = evaluate(step.getMessage());
		String title = step.getTitle();
		List<TaskAskOption> asked = step.getOptions();
		List<AgentQuestion.Option> options = new ArrayList<>(asked.size());
		for (TaskAskOption option : asked) {
			options.add(new AgentQuestion.Option(option.getCode(), option.getLabel()));
		}
		throw suspend(new Wait(WaitKind.ASK,
								path,
								statement,
								step.getVariable(),
								(title == null) ? frame().entry.title() : title,
								(message == null) ? "Choose one" : message.toString(),
								options,
								null));
	}

	@Override
	public void visit(@Nonnull TaskActionStatement step) {
		Map<String, Object> arguments = confirmed(step.getConfirmed());
		arguments.put(AgentToolNames.NAME_KEY, step.getName());
		converse(AgentToolNames.ACTION, arguments);
	}

	@Override
	public void visit(@Nonnull TaskIfStatement step) {
		String ifPath = path;
		List<TaskStatement> then = step.getThen().getStatements();
		TaskStatements otherwiseStatements = step.getElse();
		List<TaskStatement> otherwise = (otherwiseStatements == null) ? List.of() : otherwiseStatements.getStatements();
		StatementHost.runIf(host(), step.getCondition(), then, otherwise, (against, listed) -> {
			if (then.contains(listed)) {
				runListed(against, listed, then, ifPath + ".then");
			}
			else {
				runListed(against, listed, otherwise, ifPath + ".else");
			}
		});
	}

	@Override
	public void visit(@Nonnull TaskForEachStatement step) {
		Host current = host();
		int maxIterations = caller.getBudget().maxIterations();
		Integer ownMax = step.getMax();
		int max = (ownMax == null) ? maxIterations : Math.min(ownMax.intValue(), maxIterations);
		String binding = step.getBinding();
		String over;
		List<Object> items;
		String count;
		if (binding != null) {
			over = "binding " + binding;
			Rows rows = gridRows(binding, max + 1);
			items = rows.ids();
			Integer total = rows.total();
			count = (total == null) ? "more than " + max : total.toString();
		}
		else {
			String input = step.getInput();
			String name = (input != null) ? input : Objects.requireNonNull(step.getVariable(), "A forEach is over a binding, an input or a variable");
			over = ((input != null) ? "input " : "variable ") + name;
			items = current.items(name);
			count = String.valueOf(items.size());
		}
		if (items.size() > max) {
			// runForEach would refuse it with a DomainException: a run answers taskLimit
			throw new LimitReachedException(TaskCaller.MAX_ITERATIONS,
											max,
											"The forEach at " + path + " over " + over + " has " + count + " items, more than its max of " + max);
		}
		loop(new Loop(current, over, items, step.getVar(), max, step.getStatements(), path + ".body"), 0);
	}

	/**
	 * Runs a {@code forEach}'s body for its items from one of them, through {@link StatementHost#runForEach}; a body
	 * that waits adds its iteration ({@link InLoop}) to the wait's cursor.
	 *
	 * @param at the {@code forEach}; never {@code null}
	 * @param from the index of the first item to run the body for
	 */
	private void loop(@Nonnull Loop at, int from) {
		// each item's body runs against a host of its own: a new host is the next iteration
		int[] iteration = {from - 1};
		StatementHost[] item = {null};
		List<Object> items = at.items();
		List<TaskStatement> body = at.body();
		try {
			StatementHost.runForEach(at.host(), at.over(), items.subList(from, items.size()), at.itemName(), at.max(), body, (against, listed) -> {
				if (against != item[0]) {
					item[0] = against;
					iteration[0]++;
				}
				runListed(against, listed, body, at.bodyPath());
			});
		}
		catch (RunWaitsException e) {
			e.getCursor().addFirst(new InLoop(at, iteration[0]));
			throw e;
		}
	}

	/**
	 * Goes on in a {@code forEach}'s iteration a run stopped in, then runs the body for the items after it.
	 *
	 * @param at the iteration; never {@code null}
	 * @param cursor the places left inside its body; never {@code null}
	 */
	private void resumeLoop(@Nonnull InLoop at, @Nonnull Deque<Resume> cursor) {
		try {
			resumeNext(cursor);
		}
		catch (RunWaitsException e) {
			e.getCursor().addFirst(at);
			throw e;
		}
		loop(at.loop(), at.iteration() + 1);
	}

	/**
	 * A grid's rows as {@link #gridRows} read them.
	 *
	 * @param ids the rows' bizIds, in the grid's order; never {@code null}
	 * @param total how many rows the grid says it has, or {@code null} when no page said
	 */
	record Rows(@Nonnull List<Object> ids, @Nullable Integer total) {}

	/**
	 * Reads the bizIds of a grid's rows of the current view, a page of {@value AgentToolNames#MAX_ROWS_LIMIT} at a time,
	 * until it has every row or {@code most}: up to the grid's {@code total} when a page gives one, else until a page
	 * that is not full. A loop needs no more than one row over its {@code max} to refuse.
	 *
	 * @param binding the grid's binding, or a list grid's name; never {@code null}
	 * @param most the most rows to read
	 * @return the rows read, and the grid's total if a page gave one; never {@code null}
	 */
	private @Nonnull Rows gridRows(@Nonnull String binding, int most) {
		List<Object> ids = new ArrayList<>();
		Integer total = null;
		int offset = 0;
		boolean more = true;
		while (more && (ids.size() < most)) {
			Map<String, Object> arguments = onCurrent();
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.OFFSET_KEY, Integer.valueOf(offset));
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT));
			Map<String, Object> page = grid(converse(AgentToolNames.ROWS, arguments), binding);
			Set<String> pageIds = (page == null) ? Set.of() : rowIds(page);
			ids.addAll(pageIds);
			offset += AgentToolNames.MAX_ROWS_LIMIT;
			if ((page != null) && (page.get(AgentToolNames.TOTAL_KEY) instanceof Number number)) {
				total = Integer.valueOf(number.intValue());
				// an empty page ends the grid, whatever its total says
				more = (! pageIds.isEmpty()) && (offset < number.intValue());
			}
			else {
				more = pageIds.size() == AgentToolNames.MAX_ROWS_LIMIT;
			}
		}
		return new Rows(ids, total);
	}

	@Override
	public void visit(@Nonnull TaskCallStatement step) {
		Frame level = frame();
		int depth = level.depth + 1;
		int maxDepth = caller.getBudget().maxDepth();
		if (depth > maxDepth) {
			throw new LimitReachedException(TaskCaller.MAX_DEPTH, maxDepth, "The call at " + path + " is more than " + maxDepth + " calls deep");
		}
		String name = step.getTask();
		String key = (name.indexOf('.') < 0) ? level.entry.module() + '.' + name : name;
		TaskEntry callee = AgentTasks.CATALOGUE.find(user, key);
		if (callee == null) {
			throw new StepFailedException(AgentRefusal.NOT_FOUND, "There is no task " + key, null, path, statement);
		}
		List<TaskProblem> problems = calleeProblems.computeIfAbsent(callee.key(), k -> AgentTasks.check(customer, callee).problems());
		if (! problems.isEmpty()) {
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(DefaultTaskRunner.PROBLEMS_KEY, AgentTasks.problems(problems));
			throw new StepFailedException(DefaultTaskRunner.TASK_INVALID, "The task " + key + " is not valid", detail, path, statement);
		}
		TaskConfirm calleeConfirm = callee.task().getConfirm();
		if (calleeConfirm.compareTo(confirm) > 0) {
			throw new StepFailedException(AgentRefusal.UNSUPPORTED,
											"The task " + key + " is confirmed " + calleeConfirm + ", more strongly than the run (" + confirm +
												"), so the run cannot call it",
											null,
											path,
											statement);
		}
		Map<String, Object> with = new LinkedHashMap<>();
		for (TaskCallWith argument : step.getWith()) {
			with.put(argument.getInput(), DefaultTaskRunner.wire(evaluate(argument.getExpression())));
		}
		Map<String, Object> inputs;
		try {
			inputs = DefaultTaskRunner.inputs(customer, callee, with);
		}
		catch (AgentRefusal e) {
			throw new StepFailedException(e.getCode(), e.getMessage(), e.getDetail(), path, statement);
		}
		Set<String> before = caller.openKeys();
		Frame called = new Frame(callee, depth, path + ".call(" + key + ").", inputs, before);
		call(new InCall(called, before, host(), step), null);
	}

	/**
	 * Runs a called task, or goes on in it, then assigns its results; cancels the conversations it left open unless it
	 * waits, as a waiting run keeps its conversations.
	 *
	 * @param at the call; never {@code null}
	 * @param resume the places left inside the called task, or {@code null} to run it
	 * @throws RunWaitsException if the called task waits, with the call added to the cursor
	 */
	private void call(@Nonnull InCall at, @Nullable Deque<Resume> resume) {
		Frame called = at.called();
		boolean waits = false;
		try {
			if (resume == null) {
				run(called, null);
			}
			else {
				resumeNext(resume);
			}
		}
		catch (RunWaitsException e) {
			waits = true;
			e.getCursor().addFirst(at);
			throw e;
		}
		finally {
			if (! waits) {
				// the callee started with no record: its caller's is current again, whatever the callee left open
				caller.cancelOpenedSince(at.before());
			}
		}
		Host callerHost = at.callerHost();
		for (TaskCallResult result : at.step().getResults()) {
			callerHost.assign(result.getVariable(), called.variables.get(result.getOutput()));
		}
	}

	@Override
	public void visit(@Nonnull TaskFailStatement step) {
		Object message = evaluate(step.getMessage());
		throw new StepFailedException(DefaultTaskRunner.FAIL_CODE, (message == null) ? "The task failed" : message.toString(), null, path, statement);
	}

	/**
	 * Fails the run at a draft's {@code <unresolved>} placeholder. The validator refuses one in every task, so a run
	 * never meets one; this fails loudly if one does.
	 */
	@Override
	public void visit(@Nonnull TaskUnresolvedStatement step) {
		throw new StepFailedException(TaskProblem.UNRESOLVED, "The task holds an unresolved step " + step.getStep(), null, path, statement);
	}

	/**
	 * Puts a value in a map unless it is {@code null}.
	 *
	 * @param map the map; never {@code null}
	 * @param key the key; never {@code null}
	 * @param value the value, or {@code null}
	 */
	private static void putIfNotNull(@Nonnull Map<String, Object> map, @Nonnull String key, @Nullable Object value) {
		if (value != null) {
			map.put(key, value);
		}
	}
}
