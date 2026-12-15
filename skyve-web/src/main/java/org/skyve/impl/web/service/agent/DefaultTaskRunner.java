package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.TaskRunner;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskOutput;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.web.service.agent.AttributeSchemas.Shape;
import org.skyve.impl.web.service.agent.TaskFailures.CleanupFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.ExpressionFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Frame;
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
 * Runs a task straight through, for {@value AgentToolNames#RUN_TASK}: in-process, each statement as its engine call
 * through {@link org.skyve.agent.AgentService#call} as the caller ({@link TaskCaller}), interpreted by a
 * {@link TaskInterpreter}, or a Java task's class through its {@link org.skyve.metadata.task.TaskContext}.
 *
 * <p>Before any step: the task is found through the catalogue as the caller sees it ({@value AgentRefusal#NOT_FOUND}
 * for one that is unknown or not theirs to see), checked ({@link AgentTasks#check}: its file read, validated, and its
 * scan with Java actions' policies; {@value #TASK_INVALID} with {@code detail.problems}), refused
 * {@value AgentRefusal#UNSUPPORTED} if it is confirmed other than {@code none}, as a task that needs a person's
 * confirmation cannot be run by an agent yet ({@link #unsupportedConfirm}), and its inputs
 * decoded by their wire types and checked: unknown or missing ones, and a collection over its {@code max},
 * {@value AgentRefusal#BAD_REQUEST}; a value of the wrong type {@value AgentRefusal#TYPE_MISMATCH}.
 *
 * <p>A run answers {@code {run, status: "done", outputs, saved: [{module, document, bizId}]}}: the run's id, the
 * outputs the steps assigned (by a {@code get}, {@code find} or {@code call} variable of the output's name, or a Java
 * task's answer; one not assigned is left out), each as its declared type's wire value, and the records saved, in
 * order. Or it fails: a refusal of a step, a {@code find} that did not find one record ({@value #NO_MATCH},
 * {@value #AMBIGUOUS} with the candidates, {@value #TOO_MANY}), a {@code fail} ({@value #FAIL_CODE}) or a call that
 * threw ({@value #EXCEPTION_CODE}), each {@value #TASK_FAILED} with the step's path and statement and, under
 * {@value #CAUSE_KEY}, the inner code, message and detail; a hold or a question a step meets fails so too, with no
 * confirmation or question attached and the question's id left out, as nothing resumes a run. An expression
 * that fails is {@value #TASK_EXPRESSION}, a limit of the budget {@value #TASK_LIMIT}. The task's {@code onFailure} runs after a failure or an expression's,
 * not after a limit; a failure inside it answers {@value #TASK_FAILED} with both, the second under
 * {@value #CLEANUP_KEY} with its own code and message. Every detail names the run.
 *
 * <p>Each call of a run is made as the caller with the run's {@code taskRun} ({@link AgentPrincipal#withTaskRun}): the
 * run's id, then the task's key, cut to {@value #MAX_TASK_RUN} characters, the id never cut. When the run ends, done
 * or not, every conversation it opened that is still open is cancelled.
 *
 * <p>Threading: thread-safe; it keeps no state, each run its own.
 */
public final class DefaultTaskRunner implements TaskRunner {
	/** The refusal code {@value}: a task that does not validate, with {@code detail.problems}. */
	public static final String TASK_INVALID = "taskInvalid";
	/** The refusal code {@value}: a step of the run failed, with the step and the inner code and message. */
	public static final String TASK_FAILED = "taskFailed";
	/** The refusal code {@value}: an expression of the run failed. */
	public static final String TASK_EXPRESSION = "taskExpression";
	/** The refusal code {@value}: the run reached a limit of its budget. */
	public static final String TASK_LIMIT = "taskLimit";
	/** The inner code {@value}: a {@code find} that found nothing. */
	public static final String NO_MATCH = "noMatch";
	/** The inner code {@value}: a {@code find} that found 2 to 20 records, with {@code detail.candidates}. */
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

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultTaskRunner.class);

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Precondition: the thread's persistence is begun and its user is the principal's (as for
	 * 			{@link org.skyve.agent.AgentService#call}); after the run it is begun again, for the caller to roll back.
	 * 			Every failure after the run starts carries the run's id and {@value AgentToolNames#SAVED_KEY}, the records
	 * 			its {@code ok}s and {@code save}s committed (which stay committed); an exception the runner does not expect
	 * 			is logged with the run's id and answered {@value #TASK_FAILED} with the cause
	 * 			{@value #EXCEPTION_CODE}, without its message, after the run's conversations are cancelled.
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
		List<TaskProblem> problems = AgentTasks.check(customer, entry).problems();
		if (! problems.isEmpty()) {
			Map<String, Object> detail = new LinkedHashMap<>(2);
			detail.put(PROBLEMS_KEY, AgentTasks.problems(problems));
			return new AgentAnswer(null, TASK_INVALID, "The task " + key + " is not valid: describeTask lists its problems", detail, null, null);
		}
		TaskConfirm confirm = entry.task().getConfirm();
		if (confirm != TaskConfirm.none) {
			return new AgentAnswer(null, AgentRefusal.UNSUPPORTED, unsupportedConfirm(key, confirm));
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
		TaskCaller caller = new TaskCaller(principal.withTaskRun(taskRun(run, key)), TaskCaller.Budget.current(), started);
		TaskInterpreter interpreter = new TaskInterpreter(caller);
		Frame frame = new Frame(entry, 0, "", variables, Set.of());
		AgentAnswer result;
		String outcome = "failed";
		try {
			interpreter.run(frame);
			Map<String, Object> done = new LinkedHashMap<>(8);
			done.put(AgentToolNames.RUN_KEY, run);
			done.put(AgentToolNames.STATUS_KEY, AgentToolNames.DONE_STATUS);
			done.put(AgentToolNames.OUTPUTS_KEY, outputs(customer, entry, frame.getVariables()));
			done.put(AgentToolNames.SAVED_KEY, caller.getSaved());
			result = new AgentAnswer(done, null, null);
			outcome = AgentToolNames.DONE_STATUS;
		}
		catch (StepFailedException | ExpressionFailedException | LimitReachedException e) {
			Map<String, Object> detail = describe(e);
			detail.put(AgentToolNames.RUN_KEY, run);
			detail.put(AgentToolNames.SAVED_KEY, caller.getSaved());
			outcome = code(e);
			result = new AgentAnswer(null, outcome, message(e), detail, null, null);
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
			detail.put(AgentToolNames.RUN_KEY, run);
			detail.put(AgentToolNames.SAVED_KEY, caller.getSaved());
			outcome = TASK_FAILED;
			result = new AgentAnswer(null, TASK_FAILED, message(failure) + "; then its onFailure failed too", detail, null, null);
		}
		catch (RuntimeException e) {
			// a fault of the runner, not of the task: the agent hears the run and what it saved, the log the rest
			LOGGER.warn("Agent task run {} of {} failed unexpectedly", run, OWASP.sanitiseLog(key), e);
			Map<String, Object> cause = new LinkedHashMap<>(4);
			cause.put(AgentToolNames.CODE_KEY, EXCEPTION_CODE);
			cause.put(AgentToolNames.MESSAGE_KEY, "The run failed unexpectedly; the server's log has run " + run);
			Map<String, Object> detail = new LinkedHashMap<>(4);
			detail.put(CAUSE_KEY, cause);
			detail.put(AgentToolNames.RUN_KEY, run);
			detail.put(AgentToolNames.SAVED_KEY, caller.getSaved());
			outcome = TASK_FAILED;
			result = new AgentAnswer(null, TASK_FAILED, "The task failed unexpectedly", detail, null, null);
		}
		finally {
			caller.cancelOpen();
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
	 * {@inheritDoc}
	 *
	 * @implNote The 3b seam: no run waits yet, so there is no previewed run to end ({@value AgentRefusal#UNSUPPORTED}
	 * 			until the run store is built).
	 */
	@Override
	public @Nonnull AgentAnswer end(@Nonnull AgentPrincipal principal, @Nonnull String run, boolean commit) {
		return new AgentAnswer(null, AgentRefusal.UNSUPPORTED, "Ending a previewed task run is not built yet");
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The 3b seam: no run waits yet ({@value AgentRefusal#UNSUPPORTED} until the run store is built).
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return new AgentAnswer(null, AgentRefusal.UNSUPPORTED, "Confirming a task run is not built yet");
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The 3b seam: no run waits yet ({@value AgentRefusal#UNSUPPORTED} until the run store is built).
	 */
	@Override
	public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nullable String code,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return new AgentAnswer(null, AgentRefusal.UNSUPPORTED, "Answering a task run's question is not built yet");
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The 3b seam: no run waits yet, so the runner keeps no id.
	 */
	@Override
	public boolean isRunWait(@Nonnull String principalKey, @Nonnull String id) {
		return false;
	}

	/**
	 * Returns the refusal's message for a task confirmed other than {@code none}, which a run and a {@code call} give.
	 *
	 * @param key the task's key; never {@code null}
	 * @param confirm how the task is confirmed; never {@code null}
	 * @return the message; never {@code null}
	 */
	static @Nonnull String unsupportedConfirm(@Nonnull String key, @Nonnull TaskConfirm confirm) {
		return "The task " + key + " asks for a person's confirmation (confirm=" + confirm +
				"), and a task that needs a person's confirmation cannot be run by an agent yet";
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
