package org.skyve.impl.web.service.agent;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.agent.TaskEntry;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskAddStatement;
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
import org.skyve.impl.metadata.task.TaskWhere;
import org.skyve.impl.metadata.task.TaskWhereOperator;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.task.TaskZoomOutStatement;
import org.skyve.impl.web.service.agent.TaskFailures.CallRefusedException;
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
 * {@code c} and observation in the caller; the records saved; and the task levels ({@link Frame}), each with its
 * inputs and variables and the {@code forEach} variables in scope. A {@code call} runs its task in a new frame on the
 * same conversations, so a called task may work on its caller's record.
 *
 * <p>A step's path names it in its task: {@code steps[2]}, {@code steps[2].then[0]}, {@code steps[2].else[1]},
 * {@code steps[4].body[0]} in a {@code forEach}, {@code onFailure[0]}, and in a called task
 * {@code steps[5].call(kitchensink.Other).steps[0]}.
 *
 * <p>Threading: one per run, on the run's thread.
 */
final class TaskInterpreter implements TaskStatementVisitor {
	/** The {@code onFailure} variable {@value}: the path of the step that failed. */
	static final String FAILED_STEP = "failedStep";
	/** The {@code onFailure} variable {@value}: the inner code of the failure. */
	static final String FAILURE_CODE = "failureCode";
	/** The {@code onFailure} variable {@value}: the inner message of the failure. */
	static final String FAILURE_MESSAGE = "failureMessage";
	/** The most rows of a {@code find} that ask which one in 3b, and are {@value DefaultTaskRunner#AMBIGUOUS} in 3a. */
	static final int MAX_CANDIDATES = 20;
	/** The statement name of a Java task's body, in a step's path and detail. */
	static final String JAVA = "java";

	/**
	 * A task level of the run: the task, its module, how deep it is called, where its steps' paths start, and its
	 * inputs and variables with the {@code forEach} variables in scope.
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
		/** The {@code forEach} and {@code onFailure} variables in scope, innermost last. */
		private final Deque<Map<String, Object>> locals = new ArrayDeque<>();

		/**
		 * Creates a task level.
		 *
		 * @param entry the task; never {@code null}
		 * @param depth how many {@code call}s deep it is
		 * @param prefix what its steps' paths start with; never {@code null}
		 * @param inputs its inputs, decoded, by name; never {@code null}
		 */
		Frame(@Nonnull TaskEntry entry, int depth, @Nonnull String prefix, @Nonnull Map<String, Object> inputs) {
			this.entry = entry;
			this.depth = depth;
			this.prefix = prefix;
			variables.putAll(inputs);
		}

		/**
		 * Returns the task's inputs and variables, then the {@code forEach} and {@code onFailure} variables in scope,
		 * which hide them.
		 *
		 * @return a new map; never {@code null}
		 */
		@Nonnull Map<String, Object> scope() {
			Map<String, Object> result = new LinkedHashMap<>(variables);
			for (Map<String, Object> local : locals) {
				result.putAll(local);
			}
			return result;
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

	/** The run's caller. */
	private final @Nonnull TaskCaller caller;
	/** The user the run acts for. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull Customer customer;
	/** The keys of the conversations the statements work on, the current one first. */
	private final Deque<String> conversations = new ArrayDeque<>();
	/** The records saved, each its module, document and bizId, in the order first saved. */
	private final Set<List<String>> saved = new LinkedHashSet<>();
	/** The task level running. */
	private @Nullable Frame frame;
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
	 * Returns the records the run saved.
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
	 * Runs a task level: its steps or its Java class, then, should a step fail, its {@code onFailure}, before the
	 * failure goes on.
	 *
	 * @param level the task level; never {@code null}
	 * @throws StepFailedException for a step that failed
	 * @throws ExpressionFailedException for an expression that failed
	 * @throws LimitReachedException for a limit of the budget reached, with no {@code onFailure}
	 * @throws TaskFailures.CleanupFailedException for a failure inside {@code onFailure}
	 */
	void run(@Nonnull Frame level) {
		Frame outer = frame;
		frame = level;
		try {
			TaskMetaData task = level.entry.task();
			try {
				TaskStatements steps = task.getSteps();
				if (steps != null) {
					runAll(steps.getStatements(), level.prefix + "steps");
				}
				else {
					new JavaTasks(caller, user).run(level, level.prefix + JAVA);
				}
			}
			catch (StepFailedException | ExpressionFailedException e) {
				TaskStatements onFailure = task.getOnFailure();
				if (onFailure != null) {
					runOnFailure(level, onFailure, e);
				}
				throw e;
			}
		}
		finally {
			frame = outer;
		}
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
		level.locals.addLast(local);
		try {
			runAll(onFailure.getStatements(), level.prefix + "onFailure");
		}
		catch (StepFailedException | ExpressionFailedException | LimitReachedException e) {
			throw new TaskFailures.CleanupFailedException(failure, e);
		}
		finally {
			level.locals.removeLast();
		}
	}

	/**
	 * Runs statements in order.
	 *
	 * @param statements the statements; never {@code null}
	 * @param listPath the path of the list they are, such as {@code steps[2].then}; never {@code null}
	 */
	private void runAll(@Nonnull List<TaskStatement> statements, @Nonnull String listPath) {
		for (int i = 0, l = statements.size(); i < l; i++) {
			runOne(statements.get(i), listPath + '[' + i + ']');
		}
	}

	/**
	 * Runs one statement as a step: its engine calls, a refusal of which fails the step.
	 *
	 * @param step the statement; never {@code null}
	 * @param stepPath the step's path; never {@code null}
	 */
	private void runOne(@Nonnull TaskStatement step, @Nonnull String stepPath) {
		caller.checkTime();
		String outerPath = path;
		String outerStatement = statement;
		path = stepPath;
		statement = statementName(step);
		try {
			step.accept(this);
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
		}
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
	 * Returns the task level running.
	 *
	 * @return the level; never {@code null}
	 * @throws IllegalStateException if none is running
	 */
	private @Nonnull Frame frame() {
		Frame result = frame;
		if (result == null) {
			throw new IllegalStateException("No task is running");
		}
		return result;
	}

	/**
	 * Returns the key of the current conversation, popping any that ended.
	 *
	 * @return the key, or {@code null} if no conversation is open
	 */
	private @Nullable String currentOrNull() {
		String result = conversations.peekFirst();
		while ((result != null) && (! caller.isOpen(result))) {
			conversations.removeFirst();
			result = conversations.peekFirst();
		}
		return result;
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
		Map<String, Object> result = caller.call(tool, arguments);
		if (result.containsKey(AgentToolNames.OPENED_FROM_KEY) && (result.get(AgentToolNames.CONVERSATION_KEY) instanceof String webId)) {
			conversations.addFirst(AgentConversations.key(webId));
		}
		return result;
	}

	/**
	 * Evaluates an expression against the task's variables in scope and the current view.
	 *
	 * @param expression the expression; never {@code null}
	 * @return its value, or {@code null}
	 * @throws ExpressionFailedException if it fails
	 */
	private @Nullable Object evaluate(@Nonnull String expression) {
		Map<String, Object> view = Map.of();
		if ((expression.indexOf('{') >= 0) && (currentOrNull() != null)) {
			view = observation();
		}
		try {
			return TaskExpressions.evaluate(expression, frame().scope(), view);
		}
		catch (RuntimeException e) {
			throw new ExpressionFailedException("The expression " + expression + " failed: " + e.getMessage(), null, null);
		}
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
		Map<String, Object> result = caller.call(AgentToolNames.OPEN, arguments);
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
		Map<String, Object> before = observation();
		Map<String, Object> arguments = confirmed(step.getConfirmed());
		Map<String, Object> result = converse(AgentToolNames.OK, arguments);
		addSaved(before, (String) result.get(Bean.DOCUMENT_ID));
	}

	@Override
	public void visit(@Nonnull TaskSaveStatement step) {
		Map<String, Object> result = converse(AgentToolNames.SAVE, confirmed(step.getConfirmed()));
		addSaved(result, (String) result.get(Bean.DOCUMENT_ID));
	}

	@Override
	public void visit(@Nonnull TaskDeleteStatement step) {
		converse(AgentToolNames.DELETE, confirmed(step.getConfirmed()));
	}

	@Override
	public void visit(@Nonnull TaskCancelStatement step) {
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

	/**
	 * Records a record saved.
	 *
	 * @param observation an observation of the record; never {@code null}
	 * @param bizId the record's bizId, or {@code null} for none
	 */
	private void addSaved(@Nonnull Map<String, Object> observation, @Nullable String bizId) {
		Object module = observation.get(AgentToolNames.MODULE_KEY);
		Object document = observation.get(AgentToolNames.DOCUMENT_KEY);
		if ((bizId != null) && (module instanceof String moduleName) && (document instanceof String documentName)) {
			saved.add(List.of(moduleName, documentName, bizId));
		}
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
				Map<String, Object> grid = grid(result, binding);
				Set<String> after = (grid == null) ? Set.of() : rowIds(grid);
				Set<String> made = new HashSet<>(after);
				made.removeAll(before);
				if (made.size() != 1) {
					throw new StepFailedException(AgentRefusal.UNSUPPORTED,
													"The row added to " + binding + " is not among the rows the view shows",
													null,
													path,
													statement);
				}
				added = made.iterator().next();
			}
			frame().variables.put(variable, added);
		}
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
		String binding = step.getBinding();
		String grid = step.getGrid();
		Object value = evaluate(step.getExpression());
		String row = text(step.getRow());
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
			TargetMetaData metaData = Binder.getMetaDataForBinding(customer, customer.getModule(target.getOwningModuleName()), target, binding);
			return metaData.getAttribute();
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// not a binding of the document: the engine refuses it
			return null;
		}
	}

	@Override
	public void visit(@Nonnull TaskGetStatement step) {
		Map<String, Object> arguments = onCurrent();
		arguments.put(AgentToolNames.BINDING_KEY, step.getBinding());
		Map<String, Object> result = converse(AgentToolNames.GET, arguments);
		frame().variables.put(step.getVariable(), TaskValues.forExpression(result.get(AgentToolNames.VALUE_KEY)));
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
			result = caller.call(AgentToolNames.QUERY, arguments);
		}
		frame().variables.put(step.getVariable(), found(result));
	}

	/**
	 * Returns a filter term of the {@value AgentToolNames#QUERY} tool for a {@code where}.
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
		String expression = where.getExpression();
		if ((op != TaskWhereOperator.NULL) && (op != TaskWhereOperator.NOT_NULL) && (expression != null)) {
			Object value = evaluate(expression);
			if (value instanceof List<?> values) {
				List<Object> wire = new ArrayList<>(values.size());
				for (Object item : values) {
					wire.add(DefaultTaskRunner.wire(item));
				}
				result.put(AgentToolNames.VALUE_KEY, wire);
			}
			else {
				result.put(AgentToolNames.VALUE_KEY, DefaultTaskRunner.wire(value));
			}
		}
		return result;
	}

	/**
	 * Returns the bizId of the one record a {@code find} found.
	 *
	 * @param result the {@value AgentToolNames#FIND} or {@value AgentToolNames#QUERY} result; never {@code null}
	 * @return the bizId; never {@code null}
	 * @throws StepFailedException {@value DefaultTaskRunner#NO_MATCH} for none, {@value DefaultTaskRunner#AMBIGUOUS}
	 * 			with the candidates for 2 to {@value #MAX_CANDIDATES}, {@value DefaultTaskRunner#TOO_MANY} for more
	 */
	private @Nonnull String found(@Nonnull Map<String, Object> result) {
		List<?> rows = (result.get(AgentToolNames.ROWS_KEY) instanceof List<?> list) ? list : List.of();
		int total = (result.get(AgentToolNames.TOTAL_ROWS_KEY) instanceof Number number) ? number.intValue() : rows.size();
		if (total == 0) {
			throw new StepFailedException(DefaultTaskRunner.NO_MATCH, "Nothing matched", null, path, statement);
		}
		if (total > MAX_CANDIDATES) {
			throw new StepFailedException(DefaultTaskRunner.TOO_MANY, total + " records matched; at most " + MAX_CANDIDATES + " can be chosen from", null, path, statement);
		}
		if (total > 1) {
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(DefaultTaskRunner.CANDIDATES_KEY, candidates(rows));
			throw new StepFailedException(DefaultTaskRunner.AMBIGUOUS, total + " records matched", detail, path, statement);
		}
		Object row = rows.isEmpty() ? null : rows.get(0);
		if ((row instanceof Map<?, ?> entry) && (entry.get(Bean.DOCUMENT_ID) instanceof String bizId)) {
			return bizId;
		}
		throw new IllegalStateException("The record found has no bizId");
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

	@Override
	public void visit(@Nonnull TaskActionStatement step) {
		Map<String, Object> arguments = confirmed(step.getConfirmed());
		arguments.put(AgentToolNames.NAME_KEY, step.getName());
		converse(AgentToolNames.ACTION, arguments);
	}

	@Override
	public void visit(@Nonnull TaskIfStatement step) {
		String condition = step.getCondition();
		Object value = evaluate(condition);
		if (! (value instanceof Boolean test)) {
			throw new ExpressionFailedException("The condition " + condition + " is not true or false", null, null);
		}
		String ifPath = path;
		if (test.booleanValue()) {
			runAll(step.getThen().getStatements(), ifPath + ".then");
		}
		else {
			TaskStatements otherwise = step.getElse();
			if (otherwise != null) {
				runAll(otherwise.getStatements(), ifPath + ".else");
			}
		}
	}

	@Override
	public void visit(@Nonnull TaskForEachStatement step) {
		int maxIterations = caller.getBudget().maxIterations();
		Integer max = step.getMax();
		List<Object> items = items(step);
		int size = items.size();
		if ((max != null) && (size > max.intValue())) {
			throw new LimitReachedException(TaskCaller.MAX_ITERATIONS,
											max.intValue(),
											"The forEach at " + path + " would iterate " + size + " times, over its max of " + max);
		}
		if (size > maxIterations) {
			throw new LimitReachedException(TaskCaller.MAX_ITERATIONS,
											maxIterations,
											"The forEach at " + path + " would iterate " + size + " times, over " + maxIterations);
		}
		String variable = step.getVar();
		String bodyPath = path + ".body";
		Frame level = frame();
		for (Object item : items) {
			Map<String, Object> local = new LinkedHashMap<>(2);
			if (variable != null) {
				local.put(variable, item);
			}
			level.locals.addLast(local);
			try {
				runAll(step.getStatements(), bodyPath);
			}
			finally {
				level.locals.removeLast();
			}
		}
	}

	/**
	 * Returns a snapshot of what a {@code forEach} iterates over: a collection input's items, a variable's list, or a
	 * grid's rows by bizId, read through {@value AgentToolNames#ROWS} a page at a time.
	 *
	 * @param step the {@code forEach}; never {@code null}
	 * @return a new list; never {@code null}
	 * @throws ExpressionFailedException for an input or variable that is not a list
	 */
	private @Nonnull List<Object> items(@Nonnull TaskForEachStatement step) {
		String binding = step.getBinding();
		if (binding != null) {
			return gridRows(binding);
		}
		String name = (step.getInput() != null) ? step.getInput() : step.getVariable();
		Object value = (name == null) ? null : frame().scope().get(name);
		if (value == null) {
			return List.of();
		}
		if (value instanceof List<?> list) {
			return new ArrayList<>(list);
		}
		throw new ExpressionFailedException("The forEach's " + name + " is not a list", null, null);
	}

	/**
	 * Returns the bizIds of every row of a grid of the current view, read a page at a time, up to one more than the
	 * loop may take.
	 *
	 * @param binding the grid's binding, or a list grid's name; never {@code null}
	 * @return the bizIds, in the grid's order; never {@code null}
	 */
	private @Nonnull List<Object> gridRows(@Nonnull String binding) {
		int most = caller.getBudget().maxIterations() + 1;
		List<Object> result = new ArrayList<>();
		int offset = 0;
		while (result.size() < most) {
			Map<String, Object> arguments = onCurrent();
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.OFFSET_KEY, Integer.valueOf(offset));
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT));
			Map<String, Object> page = grid(converse(AgentToolNames.ROWS, arguments), binding);
			Set<String> ids = (page == null) ? Set.of() : rowIds(page);
			result.addAll(ids);
			offset += AgentToolNames.MAX_ROWS_LIMIT;
			Object total = (page == null) ? null : page.get(AgentToolNames.TOTAL_KEY);
			if (ids.isEmpty() || (! (total instanceof Number number)) || (offset >= number.intValue())) {
				break;
			}
		}
		return result;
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
		TaskMetaData task = callee.task();
		List<TaskProblem> problems = TaskValidator.validate(customer, customer.getModule(callee.module()), task, callee.store());
		if (! problems.isEmpty()) {
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(DefaultTaskRunner.PROBLEMS_KEY, AgentTasks.problems(problems));
			throw new StepFailedException(DefaultTaskRunner.TASK_INVALID, "The task " + key + " is not valid", detail, path, statement);
		}
		if (task.getConfirm() != TaskConfirm.none) {
			throw new StepFailedException(AgentRefusal.UNSUPPORTED,
											"The task " + key + " is confirmed " + task.getConfirm() + ", which a call cannot be until phase 3b",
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
		Frame called = new Frame(callee, depth, path + ".call(" + key + ").", inputs);
		run(called);
		for (TaskCallResult result : step.getResults()) {
			level.variables.put(result.getVariable(), called.variables.get(result.getOutput()));
		}
	}

	@Override
	public void visit(@Nonnull TaskFailStatement step) {
		Object message = evaluate(step.getMessage());
		throw new StepFailedException(DefaultTaskRunner.FAIL_CODE, (message == null) ? "The task failed" : message.toString(), null, path, statement);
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
