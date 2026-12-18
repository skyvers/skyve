package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.skyve.agent.AgentAnswer;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.task.TaskWhereOperator;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.Attribute.UsageType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads the steps of a session or a script into drafted statements (R5.2.2, steps 2 to 6 and 8): drops what a task
 * does not repeat, maps each call to its statements, and classifies each value a call set against what the answers
 * showed (for answered calls), with the decisions each choice leaves and the steps it cannot carry.
 *
 * <p>Dropped: refused calls; reads
 * ({@code observe}, {@code get}, {@code find}, {@code rows}, {@code query}, {@code download} and the catalogue and
 * discovery tools), each kept only as the evidence of a later call; a {@code set} of a binding that a later
 * {@code set} of the same conversation overwrites before anything else happens there; and, for an answered call, a
 * {@code set} of the value the field already showed. A value is never written as a literal: it is a candidate input
 * (bound to the attribute it sets, so typed by metadata), a {@code find} by the text that chose a record, the
 * variable of a statement that made or found it, or the saver's own identity as an expression.
 *
 * <p>Threading: one per build.
 */
final class DraftReader {
	/** The decision {@value}: what the task is called and what it says. */
	static final String NAME_DECISION = "name";
	/** The decision {@value}: a value the session typed, now an input. */
	static final String INPUT_DECISION = "input";
	/** The decision {@value}: a record set through {@code find} by text. */
	static final String LOOKUP_DECISION = "lookup";
	/** The decision {@value}: a lookup's text taken from what it showed. */
	static final String LOOKUP_TEXT_DECISION = "lookupText";
	/** The decision {@value}: the saver's own identity, now an expression. */
	static final String IDENTITY_DECISION = "identity";
	/** The decision {@value}: a value the application showed, read and set again. */
	static final String ECHOED_DECISION = "echoed";
	/** The decision {@value}: a value the application worked out, offered as an output. */
	static final String OUTPUT_DECISION = "output";
	/** The decision {@value}: an existing record opened by its bizId, now an input. */
	static final String OPENED_DECISION = "openedRecord";
	/** The decision {@value}: a row found by its columns. */
	static final String ROW_FINDER_DECISION = "rowFinder";
	/** The decision {@value}: a row found by its document's business key and the text that chose it (decision 185). */
	static final String KEY_FINDER_DECISION = "keyFinder";
	/** How the reason of a record opened from rows no {@code find} can be written for starts. */
	static final String CHOSEN_FROM_ROWS = "The record opened was chosen from rows the draft cannot find again";
	/** The decision {@value}: the refused calls left out. */
	static final String REFUSED_DECISION = "refused";
	/** The decision {@value}: a question a call asked, which a run asks again. */
	static final String QUESTION_DECISION = "question";
	/** The decision {@value}: a person confirmed a call, or the agent confirmed a confirmation text. */
	static final String CONFIRMED_DECISION = "confirmed";
	/** The decision {@value}: another task run, now a {@code call}. */
	static final String CALL_DECISION = "call";
	/** The decision {@value}: a run the session discarded. */
	static final String DISCARDED_DECISION = "discardedRun";
	/** The decision {@value}: a task run that asked a question, whose inputs the session log did not keep. */
	static final String CALL_INPUTS_DECISION = "callInputs";
	/** The decision {@value}: a list column that does not resolve, found by as a text input. */
	static final String COLUMN_DECISION = "column";
	/**
	 * The tools that only read, which a task has nothing to repeat for: every other tool has a statement, or is
	 * unresolved.
	 */
	static final Set<String> READ_TOOLS = Set.of(AgentToolNames.DESCRIBE_SYSTEM,
													AgentToolNames.DESCRIBE_DOCUMENT,
													AgentToolNames.SEARCH_METADATA,
													AgentToolNames.OBSERVE,
													AgentToolNames.ROWS,
													AgentToolNames.DOWNLOAD,
													AgentToolNames.SEARCH_TASKS,
													AgentToolNames.DESCRIBE_TASK,
													AgentToolNames.DRAFT_TASK);

	/** The shortest text taken as one the application showed and the agent copied. */
	private static final int MIN_ECHOED = 4;
	/** How a reason names a document's business key, after the document's name. */
	private static final String BUSINESS_KEY = "'s business key, ";
	/**
	 * A business key's expression that is one attribute: one binding in braces, such as <code>{name}</code> or
	 * <code>{contact.name}</code>. A malformed dotted binding matches no list column, so its key stays unresolved.
	 */
	private static final Pattern ONE_BINDING = Pattern.compile("\\{([A-Za-z_][\\w.]*)\\}");

	/** The customer whose metadata types the values. */
	private final @Nonnull Customer customer;
	/** The user the draft is for, or {@code null}. */
	private final @Nullable User saver;
	/** The statements, in order. */
	final @Nonnull List<DraftOp> ops = new ArrayList<>();
	/** The decisions, in order. */
	final @Nonnull List<DraftDecision> decisions = new ArrayList<>();
	/** The steps the draft could not carry, in order. */
	final @Nonnull List<DraftUnresolved> unresolved = new ArrayList<>();
	/** The names of the variables the statements define. */
	final @Nonnull Set<String> variables = new HashSet<>();
	/** Whether a call needs the person to confirm the task: a held call, or a confirmation text the agent confirmed. */
	boolean human;

	/** Every call by sequence, for {@link DraftCall#answerOf(int)}. */
	private final Map<Integer, DraftCall> bySequence = new HashMap<>();
	/** The sequences a later call refers to through {@link DraftCall#answerOf(int)}. */
	private final Set<Integer> referenced = new HashSet<>();
	/** The values each frame shows, by conversation and document. */
	private final Map<String, Map<String, Object>> known = new HashMap<>();
	/** The values a call entering a frame showed, for the conversation's next call. */
	private final Map<String, Map<String, Object>> entered = new HashMap<>();
	/** The bindings the agent set, by conversation and document. */
	private final Map<String, Set<String>> setByAgent = new HashMap<>();
	/** The last {@code find} of each lookup, by conversation and binding. */
	private final Map<String, DraftCall> finds = new HashMap<>();
	/** The last call of each conversation refused for a question. */
	private final Map<String, DraftCall> asked = new HashMap<>();
	/** The {@code set}s of each conversation since anything else happened there, by binding. */
	private final Map<String, Map<String, DraftOp>> pendingSets = new HashMap<>();
	/** The variable of the statement that made each row, by its bizId. */
	private final Map<String, String> rowVariables = new HashMap<>();
	/** The variable of the statement each answer defines, by the call's sequence. */
	private final Map<Integer, String> answerVariables = new HashMap<>();
	/** The {@code query} call that offered each row, by its bizId. */
	private final Map<String, DraftCall> queried = new HashMap<>();
	/** The values the application worked out, offered as outputs: by binding, where it was worked out. */
	private final Map<String, Candidate> candidateOutputs = new LinkedHashMap<>();
	/** The sequences of the refused calls left out. */
	private final List<Integer> refused = new ArrayList<>();

	/**
	 * Creates a reader.
	 *
	 * @param customer the customer whose metadata types the values; never {@code null}
	 * @param saver the user the draft is for, or {@code null}
	 */
	DraftReader(@Nonnull Customer customer, @Nullable User saver) {
		this.customer = customer;
		this.saver = saver;
	}

	/**
	 * Reads the steps.
	 *
	 * @param steps the steps, in sequence order; never {@code null}
	 */
	void read(@Nonnull List<DraftStep> steps) {
		for (DraftStep step : steps) {
			if (step instanceof DraftCall call) {
				bySequence.put(Integer.valueOf(call.sequence()), call);
				references(call.arguments());
			}
		}
		for (DraftStep step : steps) {
			if (step instanceof DraftUnresolved given) {
				markUnresolved(given.sequence(), null, given.step(), given.reason());
			}
			else {
				call((DraftCall) step);
			}
		}
		if (! refused.isEmpty()) {
			decide(REFUSED_DECISION, "The session's refused calls are left out: they changed nothing", List.copyOf(refused));
		}
		for (Map.Entry<String, Candidate> output : candidateOutputs.entrySet()) {
			Candidate where = output.getValue();
			String binding = output.getKey();
			String document = where.document();
			decide(OUTPUT_DECISION,
					binding + " was worked out by the application (" + document + "): to return it, add <get binding=\"" + binding +
						"\" variable=\"" + binding + "\"/> where it shows the value and <output name=\"" + binding + "\" document=\"" +
						document + "\" attribute=\"" + binding + "\"/>",
					List.of(where.sequence()));
		}
	}

	/**
	 * Notes the earlier calls an argument value refers to through {@link DraftCall#answerOf(int)}, at any depth.
	 *
	 * @param value the value, or {@code null}
	 */
	private void references(@Nullable Object value) {
		Integer sequence = DraftCall.answeredBy(value);
		if (sequence != null) {
			referenced.add(sequence);
		}
		else if (value instanceof Map<?, ?> map) {
			for (Object item : map.values()) {
				references(item);
			}
		}
		else if (value instanceof List<?> list) {
			for (Object item : list) {
				references(item);
			}
		}
	}

	/**
	 * Reads one call.
	 *
	 * @param call the call; never {@code null}
	 */
	private void call(@Nonnull DraftCall call) {
		String conversation = call.conversation();
		String refusal = call.refusal();
		Integer sequence = Integer.valueOf(call.sequence());
		if (refusal != null) {
			refused.add(sequence);
			if (AgentAnswer.QUESTION_PENDING.equals(refusal)) {
				asked.put(String.valueOf(conversation), call);
			}
			return;
		}
		String frame = frame(call);
		Map<String, Object> entry = (conversation == null) ? null : entered.remove(conversation);
		if (entry != null) {
			known.put(frame, new HashMap<>(entry));
		}
		String tool = call.tool();
		String answerCode = call.answerCode();
		if (answerCode != null) {
			decide(QUESTION_DECISION,
					"The " + tool + " asked the person a question, answered " + answerCode + ": a run asks it again, of whoever runs the task",
					List.of(sequence));
		}
		if (call.personConfirmed()) {
			human = true;
			decide(CONFIRMED_DECISION,
					"The person confirmed the " + tool + ": the task is confirmed human, so whoever runs it confirms the run",
					List.of(sequence));
		}
		map(call, tool, frame);
		after(call, tool, frame);
	}

	/**
	 * Maps a call that answered to its statements.
	 *
	 * @param call the call; never {@code null}
	 * @param tool its tool; never {@code null}
	 * @param frame its frame's key in {@link #known}; never {@code null}
	 */
	private void map(@Nonnull DraftCall call, @Nonnull String tool, @Nonnull String frame) {
		Map<String, Object> arguments = call.arguments();
		switch (tool) {
			case AgentToolNames.OPEN -> open(call);
			case AgentToolNames.SET -> set(call, frame);
			case AgentToolNames.ATTACH -> attach(call);
			case AgentToolNames.FIND -> finds.put(call.conversation() + "#" + arguments.get(AgentToolNames.BINDING_KEY), call);
			case AgentToolNames.GET -> get(call, frame);
			case AgentToolNames.QUERY -> query(call);
			case AgentToolNames.ACTION -> confirmable(call, DraftOp.ACTION).attribute(DraftOp.NAME, text(arguments.get(AgentToolNames.NAME_KEY)));
			case AgentToolNames.SAVE -> confirmable(call, DraftOp.SAVE);
			case AgentToolNames.OK -> confirmable(call, DraftOp.OK);
			case AgentToolNames.DELETE -> confirmable(call, DraftOp.DELETE);
			case AgentToolNames.CANCEL -> boundary(call, DraftOp.CANCEL);
			case AgentToolNames.ZOOM_OUT -> boundary(call, DraftOp.ZOOM_OUT);
			case AgentToolNames.ZOOM_IN, AgentToolNames.SELECT, AgentToolNames.REMOVE -> row(call, tool);
			case AgentToolNames.ADD -> add(call);
			case AgentToolNames.ANSWER -> answer(call, frame);
			case AgentToolNames.RUN_TASK -> runTask(call);
			case AgentToolNames.END_TASK -> endTask(call);
			default -> other(call, tool);
		}
	}

	/**
	 * Maps a call of a tool with no case of its own: a surfaced task's is a {@code call} of the task, a read is nothing
	 * to repeat, and any other is unresolved.
	 *
	 * @param call the call; never {@code null}
	 * @param tool its tool; never {@code null}
	 */
	private void other(@Nonnull DraftCall call, @Nonnull String tool) {
		String module = surfacedModule(tool);
		if (module != null) {
			int separator = tool.lastIndexOf(AgentToolNames.SURFACED_SEPARATOR);
			callTask(call, module + '.' + tool.substring(separator + 1), call.arguments());
		}
		else if (! READ_TOOLS.contains(tool)) {
			markUnresolved(call, "The " + tool + " has no task statement: write the steps it took, or leave it out");
		}
	}

	/**
	 * Returns the module of a surfaced task's tool, named {@code <module>_<Name>}, the task's name having no
	 * {@value AgentToolNames#SURFACED_SEPARATOR}.
	 *
	 * @param tool the tool's name; never {@code null}
	 * @return the module's name, or {@code null} when the tool is not a surfaced task's
	 */
	static @Nullable String surfacedModule(@Nonnull String tool) {
		int separator = tool.lastIndexOf(AgentToolNames.SURFACED_SEPARATOR);
		return (separator > 0) ? tool.substring(0, separator) : null;
	}

	/**
	 * Keeps what a call's answer showed: a frame it entered for the conversation's next call, or the values it changed
	 * in its frame, with each value the application worked out offered as an output.
	 *
	 * @param call the call; never {@code null}
	 * @param tool its tool; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 */
	private void after(@Nonnull DraftCall call, @Nonnull String tool, @Nonnull String frame) {
		Map<String, Object> changes = call.changes();
		String conversation = call.conversation();
		if (changes.isEmpty() || (conversation == null)) {
			return;
		}
		if (AgentToolNames.OPEN.equals(tool) || AgentToolNames.ZOOM_IN.equals(tool) || AgentToolNames.ZOOM_OUT.equals(tool) ||
				AgentToolNames.ADD.equals(tool) || AgentToolNames.OK.equals(tool) || AgentToolNames.CANCEL.equals(tool)) {
			entered.put(conversation, changes);
			return;
		}
		Map<String, Object> values = known.computeIfAbsent(frame, k -> new HashMap<>());
		values.putAll(changes);
		if (AgentToolNames.SET.equals(tool) || AgentToolNames.ACTION.equals(tool) || AgentToolNames.ATTACH.equals(tool)) {
			Set<String> set = setByAgent.getOrDefault(frame, Set.of());
			Candidate candidate = new Candidate(call.document(), Integer.valueOf(call.sequence()));
			for (String binding : changes.keySet()) {
				if (! set.contains(binding)) {
					candidateOutputs.putIfAbsent(binding, candidate);
				}
			}
		}
	}

	/**
	 * Returns the key of a call's frame in {@link #known}: its conversation and document.
	 *
	 * @param call the call; never {@code null}
	 * @return the key; never {@code null}
	 */
	private static @Nonnull String frame(@Nonnull DraftCall call) {
		return call.conversation() + "#" + call.module() + '.' + call.document();
	}

	/**
	 * Maps an {@code open}: {@code new} with no bizId; with one, {@code open} by a record a list {@code find} finds
	 * when a {@code query} of the session offered it ({@link #finder}), by the variable of a {@code get} that answered
	 * it, else by an input the caller fills. A record chosen from rows that no {@code find} can be written for is
	 * unresolved, saying why when the business key could not be searched.
	 *
	 * @param call the call; never {@code null}
	 */
	private void open(@Nonnull DraftCall call) {
		Map<String, Object> arguments = call.arguments();
		String module = text(arguments.get(AgentToolNames.MODULE_KEY));
		String document = text(arguments.get(AgentToolNames.DOCUMENT_KEY));
		Object bizId = arguments.get(Bean.DOCUMENT_ID);
		int sequence = call.sequence();
		String conversation = call.conversation();
		if (bizId == null) {
			add(new DraftOp(DraftOp.NEW, sequence, module, document, conversation))
				.attribute(DraftOp.DOCUMENT_ATTRIBUTE, document).attribute(DraftOp.MODULE_ATTRIBUTE, module);
			return;
		}
		DraftCall query = queryOf(bizId);
		Found found = (query == null) ? null : finder(call, query, bizId);
		String variable = (found == null) ? null : found.variable();
		Integer answeredBy = DraftCall.answeredBy(bizId);
		String answer = ((query == null) && (answeredBy != null)) ? answerVariables.get(answeredBy) : null;
		DraftSlot slot;
		if (variable != null) {
			slot = DraftSlot.fixed(variable(variable));
		}
		else if (answer != null) {
			slot = DraftSlot.fixed(variable(answer));
		}
		else if ((query != null) || (answeredBy != null)) {
			String why = (found == null) ? null : found.why();
			markUnresolved(call, CHOSEN_FROM_ROWS + ((why == null) ? "" : ": " + why) + ": " +
						"find it with <find document> and <where> terms, or take its bizId as an input");
			return;
		}
		else {
			slot = DraftSlot.typed(lowerFirst(String.valueOf(document)) + "Id", TaskInputType.text, bizId, false);
			decide(OPENED_DECISION,
					"The session opened an existing " + document + ": the draft takes its bizId as an input; or find it by its " +
						"values with <find document> and <where> terms, so the caller need not know the bizId",
					List.of(Integer.valueOf(sequence)));
		}
		add(new DraftOp(DraftOp.OPEN, sequence, module, document, conversation))
			.attribute(DraftOp.DOCUMENT_ATTRIBUTE, document).attribute(DraftOp.MODULE_ATTRIBUTE, module).slot(DraftOp.BIZ_ID, slot);
	}

	/**
	 * Returns the {@code query} call that offered a record, if the session ran one.
	 *
	 * @param bizId the record's bizId, or an {@link DraftCall#answerOf(int)} value; never {@code null}
	 * @return the call, or {@code null}
	 */
	private @Nullable DraftCall queryOf(@Nonnull Object bizId) {
		Integer sequence = DraftCall.answeredBy(bizId);
		if (sequence != null) {
			DraftCall answered = bySequence.get(sequence);
			return ((answered != null) && AgentToolNames.QUERY.equals(answered.tool())) ? answered : null;
		}
		return queried.get(String.valueOf(bizId));
	}

	/**
	 * Keeps a {@code query}'s rows as the evidence of a later {@code open}.
	 *
	 * @param call the call; never {@code null}
	 */
	private void query(@Nonnull DraftCall call) {
		for (Map<String, Object> row : call.rows()) {
			if (row.get(Bean.DOCUMENT_ID) instanceof String bizId) {
				queried.put(bizId, call);
			}
		}
	}

	/**
	 * Adds a list {@code find} for a record a {@code query} offered: its filter's terms, each value an input; with no
	 * term, the fewest of the chosen row's columns (one or two) whose values only it has among the rows the query
	 * answered; with no such columns, its document's business key ({@link #keyFinder}). The finder is a decision: a
	 * runner's data differs from the session's.
	 *
	 * @param call the call that used the record; never {@code null}
	 * @param query the {@code query} call; never {@code null}
	 * @param bizId the record's bizId, or an {@link DraftCall#answerOf(int)} value; never {@code null}
	 * @return the variable the {@code find} sets, or none when no finder can be made, with why when the business key
	 * 			could not be searched; never {@code null}
	 */
	private @Nonnull Found finder(@Nonnull DraftCall call, @Nonnull DraftCall query, @Nonnull Object bizId) {
		Map<String, Object> arguments = query.arguments();
		String module = text(arguments.get(AgentToolNames.MODULE_KEY));
		String queryName = text(arguments.get(AgentToolNames.QUERY_KEY));
		String document = text(arguments.get(AgentToolNames.DOCUMENT_KEY));
		String driving = driving(module, queryName, document);
		if ((module == null) || (driving == null)) {
			return Found.NONE;
		}
		Integer querySequence = Integer.valueOf(query.sequence());
		Integer sequence = Integer.valueOf(call.sequence());
		DraftOp find = new DraftOp(DraftOp.FIND, querySequence.intValue(), module, driving, null)
							.attribute(DraftOp.MODULE_ATTRIBUTE, module).attribute(DraftOp.DOCUMENT_ATTRIBUTE, (queryName == null) ? driving : null)
							.attribute(DraftOp.QUERY, queryName);
		if (! filterWheres(find, querySequence, module, driving, arguments.get(AgentToolNames.FILTER_KEY))) {
			return Found.NONE;
		}
		String by = "by the query's filter";
		if (find.wheres.isEmpty()) {
			List<Map<String, Object>> rows = query.rows();
			List<String> columns = distinguishing(rows, bizId);
			if (columns.isEmpty()) {
				return keyFinder(call, query, find, bizId, module, driving, queryName);
			}
			Map<String, Object> chosen = cells(Objects.requireNonNull(rowOf(rows, bizId)));
			for (String column : columns) {
				DraftSlot slot = slot(querySequence, module, driving, column, chosen.get(column), false);
				find.wheres.add(new DraftOp.Where(column, TaskWhereOperator.EQUALS, slot));
			}
			by = "by " + String.join(" and ", columns) + ", which only that row had among the rows the session saw";
		}
		String variable = newVariable(lowerFirst(driving) + "Id");
		find.attribute(DraftOp.VARIABLE, variable);
		find.calls.add(sequence);
		add(find);
		decide(ROW_FINDER_DECISION,
				"The " + call.tool() + " used a row of " + ((queryName == null) ? driving : queryName) + " that the session's query offered: the draft finds it " +
					by + ", and a run fails unless exactly one row matches: check this finds the record you mean for every run",
				List.of(querySequence, sequence));
		return new Found(variable, null);
	}

	/**
	 * What a finder found: the variable a {@code find} sets, or why no {@code find} could be written.
	 *
	 * @param variable the {@code find}'s variable, or {@code null} when none was written
	 * @param why why none was written, or {@code null} when one was, or when there is nothing more to say than that
	 */
	private record Found(@Nullable String variable, @Nullable String why) {
		/** Nothing found, with nothing more to say. */
		static final Found NONE = new Found(null, null);
	}

	/**
	 * A list's column that holds its document's business key, or why there is none.
	 *
	 * @param binding the column's binding, or {@code null} when there is none
	 * @param personal whether the document's business key is {@code personal} or stricter, so its text is never shown
	 * @param why why there is no such column, or {@code null} when there is
	 */
	private record KeyColumn(@Nullable String binding, boolean personal, @Nullable String why) {
		/**
		 * Makes the reason there is no such column.
		 *
		 * @param why the reason; never {@code null}
		 * @return the reason; never {@code null}
		 */
		static @Nonnull KeyColumn none(@Nonnull String why) {
			return new KeyColumn(null, false, why);
		}
	}

	/**
	 * Adds a list {@code find} for a record chosen from a {@code query}'s rows that no filter or column singles out
	 * (decision 185): by its document's business key, when that is one text attribute the list shows in a column a
	 * filter can name, compared with the text that chose the row, an input. A row the session's query answered is found
	 * by a key equal to the one the row showed; a script's row found by its text (the query not answered, the text in
	 * the {@code open}'s {@code shown}, under {@code bizId}) by a key that contains the text, as the row contained it.
	 * Either can find a record other than the one the list showed first, or several (a run then asks which), so a
	 * {@value #KEY_FINDER_DECISION} decision names the document and the text, unless the text holds personal data: the
	 * key's attribute or the document's business key is {@code personal} or stricter.
	 *
	 * @param call the call that used the record; never {@code null}
	 * @param query the {@code query} call; never {@code null}
	 * @param find the {@code find}, with no term yet; never {@code null}
	 * @param bizId the record's bizId, or an {@link DraftCall#answerOf(int)} value; never {@code null}
	 * @param module the list's module; never {@code null}
	 * @param driving the list's document; never {@code null}
	 * @param queryName the list's query, or {@code null} for the document's own list
	 * @return the variable the {@code find} sets, or why the business key cannot be searched; never {@code null}
	 */
	private @Nonnull Found keyFinder(@Nonnull DraftCall call,
										@Nonnull DraftCall query,
										@Nonnull DraftOp find,
										@Nonnull Object bizId,
										@Nonnull String module,
										@Nonnull String driving,
										@Nullable String queryName) {
		String listName = (queryName == null) ? driving : queryName;
		KeyColumn key;
		try {
			key = keyColumn(module, driving, queryName, listName);
		}
		catch (MetaDataException e) {
			return new Found(null, listName + " does not resolve (" + e.getMessage() + "), so its business key cannot be searched");
		}
		String column = key.binding();
		if (column == null) {
			return new Found(null, key.why());
		}
		// a session's query answered the row, whose key it showed; a script's did not, and the text that chose the row is shown
		Map<String, Object> row = rowOf(query.rows(), bizId);
		boolean answered = (row != null);
		String text = (row != null) ? text(cells(row).get(column)) : call.shown().get(Bean.DOCUMENT_ID);
		if (text == null) {
			return new Found(null, "nothing shows the text of the row's " + column + ", " + driving + BUSINESS_KEY + "to find it by");
		}
		Integer querySequence = Integer.valueOf(query.sequence());
		Integer sequence = Integer.valueOf(call.sequence());
		DraftSlot slot = slot(querySequence, module, driving, column, text, key.personal());
		TaskWhereOperator op = answered ? TaskWhereOperator.EQUALS : TaskWhereOperator.CONTAINS;
		find.wheres.add(new DraftOp.Where(column, op, slot));
		String variable = newVariable(lowerFirst(driving) + "Id");
		find.attribute(DraftOp.VARIABLE, variable);
		find.calls.add(sequence);
		add(find);
		decide(KEY_FINDER_DECISION,
				"The " + call.tool() + " used the row of " + listName + " that showed " +
					(slot.personal ? "a text that holds personal data" : "'" + text + "'") + ", which nothing else the session kept singles out: the draft finds the " + driving + " whose business key, " + column + ", " +
					((op == TaskWhereOperator.CONTAINS) ? "contains" : "is") + " that text, an input. It can find a record other than the one the list showed first: when several " +
					"match, a run asks which, and when none does (the text was in another column, or the record is gone) the run fails: check it " +
					"finds the record you mean",
				List.of(querySequence, sequence));
		return new Found(variable, null);
	}

	/**
	 * Returns the column of a list that holds its document's business key: the one attribute the key's expression is,
	 * when it is of a text type (text, memo, markup, colour or id) and the list shows it in a filterable column an agent
	 * may see (as the {@code query} tool takes a filter). Only a text key is searched: a script's row is found by
	 * {@code contains}, which the {@code query} tool takes only for text, and a session's by the text its cell showed.
	 *
	 * @param module the list's module; never {@code null}
	 * @param driving the list's document; never {@code null}
	 * @param queryName the list's query, or {@code null} for the document's own list
	 * @param listName the list's name, for why: its query's, else its document's; never {@code null}
	 * @return the column, with whether the document's business key is personal, or why there is none; never
	 * 			{@code null}
	 * @throws MetaDataException if the module, the document or the list does not resolve
	 */
	private @Nonnull KeyColumn keyColumn(@Nonnull String module, @Nonnull String driving, @Nullable String queryName, @Nonnull String listName) {
		Module listModule = customer.getModule(module);
		MetaDataQueryDefinition list = (queryName == null) ?
											listModule.getDocumentDefaultQuery(customer, driving) :
											listModule.getMetaDataQuery(queryName);
		if (list == null) {
			return KeyColumn.none(queryName + " is not a query of " + module + ", so its business key cannot be searched");
		}
		Module documentModule = list.getDocumentModule(customer);
		Document document = documentModule.getDocument(customer, driving);
		String expression = document.getBizKeyExpression();
		if (expression == null) {
			return KeyColumn.none(driving + "'s business key is made by code, so no column of " + listName + " holds it for a find to search");
		}
		Matcher key = ONE_BINDING.matcher(expression);
		if (! key.matches()) {
			return KeyColumn.none(driving + BUSINESS_KEY + expression + ", is not one attribute, so no one column of " + listName +
									" holds it for a find to search");
		}
		String binding = key.group(1);
		Attribute attribute = keyAttribute(list, documentModule, document, binding);
		if (attribute == null) {
			return KeyColumn.none(listName + " has no column of " + driving + BUSINESS_KEY + binding + ", that an agent may see and a find can filter by");
		}
		AttributeType type = attribute.getAttributeType();
		if (! isText(type)) {
			return KeyColumn.none(driving + BUSINESS_KEY + binding + ", is of type " + type + ", not a text, so a find cannot search it for the text " +
									"that chose the row");
		}
		return new KeyColumn(binding, isPersonal(document.getBizKeySensitity()), null);
	}

	/**
	 * Returns the attribute of a list's column of a binding, when the list projects it in a column a filter can name
	 * and an agent may see it: not secret, not for view only, and of a type the agent tools carry.
	 *
	 * @param list the list; never {@code null}
	 * @param documentModule the module of the list's document; never {@code null}
	 * @param document the list's document; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the attribute, or {@code null} when there is no such column
	 */
	private @Nullable Attribute keyAttribute(@Nonnull MetaDataQueryDefinition list,
												@Nonnull Module documentModule,
												@Nonnull Document document,
												@Nonnull String binding) {
		for (MetaDataQueryColumn column : list.getColumns()) {
			if ((column instanceof MetaDataQueryProjectedColumn projected) && projected.isProjected() && projected.isFilterable() &&
					binding.equals(projected.getBinding())) {
				Attribute attribute = Binder.getMetaDataForBinding(customer, documentModule, document, binding).getAttribute();
				if ((attribute != null) && (attribute.getSensitivity() != Sensitivity.secret) && (attribute.getUsage() != UsageType.view) &&
						AgentValues.isSupported(attribute.getAttributeType())) {
					return attribute;
				}
			}
		}
		return null;
	}

	/**
	 * Indicates whether an attribute type holds text that a text condition can search, as the {@code query} tool's
	 * {@code contains} takes.
	 *
	 * @param type the type; never {@code null}
	 * @return {@code true} for text, memo, markup, colour and id
	 */
	private static boolean isText(@Nonnull AttributeType type) {
		return (type == AttributeType.text) || (type == AttributeType.memo) || (type == AttributeType.markup) ||
				(type == AttributeType.colour) || (type == AttributeType.id);
	}

	/**
	 * Adds a list {@code find}'s terms from a {@code query}'s filter, each value an input.
	 *
	 * @param find the {@code find}; never {@code null}
	 * @param querySequence the {@code query} call's sequence; never {@code null}
	 * @param module the list's module; never {@code null}
	 * @param driving the list's document; never {@code null}
	 * @param filter the filter, or {@code null}
	 * @return {@code false} when a term cannot be written (an {@code in} term, or an operator a task does not have)
	 */
	private boolean filterWheres(@Nonnull DraftOp find,
									@Nonnull Integer querySequence,
									@Nonnull String module,
									@Nonnull String driving,
									@Nullable Object filter) {
		if (! (filter instanceof List<?> terms)) {
			return true;
		}
		for (Object term : terms) {
			if (! (term instanceof Map<?, ?> map)) {
				return false;
			}
			String column = text(map.get(AgentToolNames.BINDING_KEY));
			TaskWhereOperator op = operator(text(map.get(AgentToolNames.OP_KEY)));
			if ((column == null) || (op == null) || (op == TaskWhereOperator.IN)) {
				return false;
			}
			boolean valued = (op != TaskWhereOperator.NULL) && (op != TaskWhereOperator.NOT_NULL);
			find.wheres.add(new DraftOp.Where(column, op, valued ? slot(querySequence, module, driving, column, map.get(AgentToolNames.VALUE_KEY), false) : null));
		}
		return true;
	}

	/**
	 * Returns the task operator of a {@code query} filter's operator.
	 *
	 * @param code the filter's operator code, or {@code null}
	 * @return the operator, or {@code null} for none of that code
	 */
	private static @Nullable TaskWhereOperator operator(@Nullable String code) {
		for (TaskWhereOperator op : TaskWhereOperator.values()) {
			if (op.code().equals(code)) {
				return op;
			}
		}
		return null;
	}

	/**
	 * Returns the document a list drives from: the document named, or the query's.
	 *
	 * @param module the module, or {@code null}
	 * @param query the query, or {@code null}
	 * @param document the document, or {@code null}
	 * @return the document's name, or {@code null} when it cannot be read
	 */
	private @Nullable String driving(@Nullable String module, @Nullable String query, @Nullable String document) {
		if ((module == null) || (document != null)) {
			return document;
		}
		if (query == null) {
			return null;
		}
		MetaDataQueryDefinition definition = customer.getModule(module).getMetaDataQuery(query);
		return (definition == null) ? null : definition.getDocumentName();
	}

	/**
	 * Returns the fewest columns (one, else two) whose values only the chosen row has among the rows seen.
	 *
	 * @param rows the rows seen; never {@code null}
	 * @param bizId the chosen row's bizId; never {@code null}
	 * @return the columns, or none when no one or two of them single the row out
	 */
	private static @Nonnull List<String> distinguishing(@Nonnull List<Map<String, Object>> rows, @Nonnull Object bizId) {
		Map<String, Object> row = rowOf(rows, bizId);
		if (row == null) {
			return List.of();
		}
		Map<String, Object> chosen = cells(row);
		List<String> columns = new ArrayList<>();
		for (Map.Entry<String, Object> cell : chosen.entrySet()) {
			String column = cell.getKey();
			Object value = cell.getValue();
			if ((! column.startsWith("biz")) && (value != null) && (! (value instanceof Map<?, ?>))) {
				columns.add(column);
			}
		}
		for (String column : columns) {
			if (unique(rows, chosen, List.of(column))) {
				return List.of(column);
			}
		}
		for (int i = 0; i < columns.size(); i++) {
			for (int j = i + 1; j < columns.size(); j++) {
				List<String> pair = List.of(columns.get(i), columns.get(j));
				if (unique(rows, chosen, pair)) {
					return pair;
				}
			}
		}
		return List.of();
	}

	/**
	 * Indicates whether only the chosen row has its values of some columns among the rows seen.
	 *
	 * @param rows the rows; never {@code null}
	 * @param chosen the chosen row; never {@code null}
	 * @param columns the columns; never {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean unique(@Nonnull List<Map<String, Object>> rows, @Nonnull Map<String, Object> chosen, @Nonnull List<String> columns) {
		for (Map<String, Object> row : rows) {
			Map<String, Object> cells = cells(row);
			if (cells != chosen) {
				boolean same = true;
				for (String column : columns) {
					same = same && Objects.equals(cells.get(column), chosen.get(column));
				}
				if (same) {
					return false;
				}
			}
		}
		return true;
	}

	/**
	 * Returns a row's cells: a {@code query} row's {@value AgentToolNames#VALUES_KEY}, else the row itself.
	 *
	 * @param row the row; never {@code null}
	 * @return the cells, by column; never {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull Map<String, Object> cells(@Nonnull Map<String, Object> row) {
		return (row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> values) ? (Map<String, Object>) values : row;
	}

	/**
	 * Returns the row of a bizId among rows.
	 *
	 * @param rows the rows; never {@code null}
	 * @param bizId the bizId; never {@code null}
	 * @return the row, or {@code null}
	 */
	private static @Nullable Map<String, Object> rowOf(@Nonnull List<Map<String, Object>> rows, @Nonnull Object bizId) {
		for (Map<String, Object> row : rows) {
			if (bizId.equals(row.get(Bean.DOCUMENT_ID))) {
				return row;
			}
		}
		return null;
	}

	/**
	 * Maps a {@code set}: each binding and value it set, in order.
	 *
	 * @param call the call; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 */
	private void set(@Nonnull DraftCall call, @Nonnull String frame) {
		Map<String, Object> arguments = call.arguments();
		if (arguments.get(AgentToolNames.VALUES_KEY) instanceof List<?> values) {
			for (Object item : values) {
				if (item instanceof Map<?, ?> pair) {
					@SuppressWarnings("unchecked")
					Map<String, Object> typed = (Map<String, Object>) pair;
					setOne(call, frame, typed);
				}
			}
		}
		else {
			setOne(call, frame, arguments);
		}
	}

	/**
	 * Maps one binding and value of a {@code set}.
	 *
	 * @param call the call; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 * @param pair the binding, its value or members, and a cell's grid and row; never {@code null}
	 */
	private void setOne(@Nonnull DraftCall call, @Nonnull String frame, @Nonnull Map<String, Object> pair) {
		String binding = text(pair.get(AgentToolNames.BINDING_KEY));
		String grid = text(pair.get(AgentToolNames.GRID_KEY));
		if ((binding == null) || pair.containsKey(AgentToolNames.MEMBERS_KEY)) {
			markUnresolved(call, "A membership's members, or a set without a binding, cannot be drafted: write the statements");
			return;
		}
		Object value = pair.get(AgentToolNames.VALUE_KEY);
		Map<String, Object> values = known.getOrDefault(frame, Map.of());
		if (call.answered() && (grid == null) && values.containsKey(binding) && Objects.equals(values.get(binding), value) &&
				(! setByAgent.getOrDefault(frame, Set.of()).contains(binding))) {
			// the field already showed it: setting it changed nothing
			return;
		}
		setByAgent.computeIfAbsent(frame, k -> new HashSet<>()).add(binding);
		candidateOutputs.remove(binding);
		Target target = target(call, grid, binding);
		String document = call.document();
		if (target == null) {
			markUnresolved(call, binding + " is not an attribute of " + document);
			return;
		}
		DraftSlot row = null;
		if (grid != null) {
			row = rowSlot(pair.get(AgentToolNames.ROW_KEY));
			if (row == null) {
				markUnresolved(call, "A cell of a row of " + grid + " that the task did not add: " +
							"loop over the grid's rows with <forEach binding>, or add the row in the task");
				return;
			}
		}
		DraftSlot slot = value(call, frame, binding, target, value);
		if (slot == null) {
			return;
		}
		String conversation = call.conversation();
		DraftOp op = new DraftOp(DraftOp.SET, call.sequence(), call.module(), document, conversation)
						.attribute(DraftOp.GRID, grid).attribute(DraftOp.BINDING, binding).slot(DraftOp.EXPRESSION, slot);
		if (row != null) {
			op.slot(DraftOp.ROW, row);
		}
		overwrite(conversation, grid + "#" + pair.get(AgentToolNames.ROW_KEY) + "#" + binding, op);
		add(op);
	}

	/**
	 * Returns the value a {@code set} writes: the saver's own identity as an expression, a record through {@code find}
	 * by text, a value the application showed through {@code get}, the variable of the statement whose answer gives it,
	 * else a candidate input bound to the attribute.
	 *
	 * @param call the call; never {@code null}
	 * @param frame the call's frame's key; never {@code null}
	 * @param binding the binding set; never {@code null}
	 * @param target the attribute it sets; never {@code null}
	 * @param value the value set, or {@code null}
	 * @return the slot, or {@code null} when the value cannot be drafted (made unresolved)
	 */
	private @Nullable DraftSlot value(@Nonnull DraftCall call,
										@Nonnull String frame,
										@Nonnull String binding,
										@Nonnull Target target,
										@Nullable Object value) {
		Integer sequence = Integer.valueOf(call.sequence());
		String identity = identity(value);
		if (identity != null) {
			decide(IDENTITY_DECISION, binding + " was set to your own " + identity.substring(1, identity.length() - 1).toLowerCase() +
					": the draft sets it to whoever runs the task's (" + identity + ")", List.of(sequence));
			return DraftSlot.fixed(identity);
		}
		Integer answeredBy = DraftCall.answeredBy(value);
		if (target.type == AttributeType.association) {
			return association(call, binding, value, answeredBy, target.personal);
		}
		if (answeredBy != null) {
			String variable = answerVariables.get(answeredBy);
			if (variable == null) {
				markUnresolved(call, binding + " is set to what an earlier step answered, which the draft does not keep");
				return null;
			}
			return DraftSlot.fixed(variable(variable));
		}
		if (value == null) {
			markUnresolved(call, binding + " is cleared: write a set of it to {el:null}, or leave it out");
			return null;
		}
		DraftSlot echoed = echoed(call, frame, binding, target, value);
		if (echoed != null) {
			return echoed;
		}
		return DraftSlot.bound(target.module, target.document, target.attribute, value, target.personal);
	}

	/**
	 * Returns the expression of the saver's own identity a value is, if it is one.
	 *
	 * @param value the value, or {@code null}
	 * @return <code>{USERID}</code>, <code>{CONTACTID}</code>, <code>{DATAGROUPID}</code> or <code>{USERNAME}</code>, or
	 * 			{@code null}
	 */
	private @Nullable String identity(@Nullable Object value) {
		User user = saver;
		if ((user == null) || (! (value instanceof String text)) || text.isEmpty()) {
			return null;
		}
		if (text.equals(user.getId())) {
			return '{' + ExpressionEvaluator.USERID_EXPRESSION + '}';
		}
		if (text.equals(user.getContactId())) {
			return '{' + ExpressionEvaluator.CONTACTID_EXPRESSION + '}';
		}
		if (text.equals(user.getDataGroupId())) {
			return '{' + ExpressionEvaluator.DATAGROUPID_EXPRESSION + '}';
		}
		if (text.equals(user.getName())) {
			return '{' + ExpressionEvaluator.USERNAME_EXPRESSION + '}';
		}
		return null;
	}

	/**
	 * Returns the value of an association a {@code set} writes: the record a {@code find} by text finds (the text the
	 * session's {@code find} searched, else the description the lookup showed, else the text that chose it in a
	 * script), or the variable of the statement that made or found it. A record is never named by its bizId.
	 *
	 * @param call the call; never {@code null}
	 * @param binding the association's binding; never {@code null}
	 * @param value the bizId set, or an {@link DraftCall#answerOf(int)} value, or {@code null}
	 * @param answeredBy the earlier call the value stands for, or {@code null}
	 * @param personal whether the association, or its document's business key, is {@code personal} or stricter, which its
	 * 			search text input then is
	 * @return the slot, or {@code null} when it cannot be drafted (made unresolved)
	 */
	private @Nullable DraftSlot association(@Nonnull DraftCall call,
												@Nonnull String binding,
												@Nullable Object value,
												@Nullable Integer answeredBy,
												boolean personal) {
		if (value == null) {
			markUnresolved(call, binding + " is cleared: write a set of it to {el:null}, or leave it out");
			return null;
		}
		String conversation = call.conversation();
		int sequence = call.sequence();
		DraftCall find = finds.get(conversation + "#" + binding);
		DraftCall answering = (answeredBy == null) ? null : bySequence.get(answeredBy);
		if ((answering != null) && AgentToolNames.FIND.equals(answering.tool())) {
			find = answering;
		}
		else if (answeredBy != null) {
			String variable = answerVariables.get(answeredBy);
			if (variable != null) {
				return DraftSlot.fixed(variable(variable));
			}
		}
		String text = null;
		List<Integer> calls = new ArrayList<>(2);
		if ((find != null) && ((! find.answered()) || (rowOf(find.rows(), value) != null) || (answering == find))) {
			text = text(find.arguments().get(AgentToolNames.TEXT_KEY));
			calls.add(Integer.valueOf(find.sequence()));
		}
		calls.add(Integer.valueOf(sequence));
		boolean fromShown = false;
		if (text == null) {
			text = call.shown().get(binding);
			fromShown = (text != null);
		}
		if (text == null) {
			markUnresolved(call, binding + " is set to a record with no text to find it by: " +
						"add <find binding search variable/> and set it to the variable");
			return null;
		}
		String variable = newVariable(binding + "Id");
		DraftOp op = new DraftOp(DraftOp.FIND, sequence, call.module(), call.document(), conversation)
						.attribute(DraftOp.BINDING, binding)
						.slot(DraftOp.SEARCH, DraftSlot.typed(binding, TaskInputType.text, text, personal))
						.attribute(DraftOp.VARIABLE, variable);
		add(op);
		decide(fromShown ? LOOKUP_TEXT_DECISION : LOOKUP_DECISION,
				binding + (fromShown ? " was set to a record the session did not find by text: the draft finds it by the text the lookup showed" :
										" was set to a record the session found by text: the draft finds it by that text") +
					", an input; a run fails unless exactly one record matches, and asks when several do",
				calls);
		return DraftSlot.fixed(variable(variable));
	}

	/**
	 * Returns a value the application showed in another field of the frame, which the agent copied, as a
	 * {@code get} of that field into a variable: text of at least {@value #MIN_ECHOED} characters set on a text field.
	 *
	 * @param call the call; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 * @param binding the binding set; never {@code null}
	 * @param target the attribute it sets; never {@code null}
	 * @param value the value; never {@code null}
	 * @return the variable's slot, or {@code null} when the value was not copied
	 */
	private @Nullable DraftSlot echoed(@Nonnull DraftCall call,
										@Nonnull String frame,
										@Nonnull String binding,
										@Nonnull Target target,
										@Nonnull Object value) {
		if ((! call.answered()) || (! (value instanceof String text)) || (text.length() < MIN_ECHOED) ||
				((target.type != AttributeType.text) && (target.type != AttributeType.memo))) {
			return null;
		}
		Set<String> set = setByAgent.getOrDefault(frame, Set.of());
		for (Map.Entry<String, Object> shown : known.getOrDefault(frame, Map.of()).entrySet()) {
			String source = shown.getKey();
			if ((! source.equals(binding)) && (! set.contains(source)) && text.equals(shown.getValue())) {
				String variable = newVariable(source);
				int sequence = call.sequence();
				add(new DraftOp(DraftOp.GET, sequence, call.module(), call.document(), call.conversation())
						.attribute(DraftOp.BINDING, source).attribute(DraftOp.VARIABLE, variable));
				decide(ECHOED_DECISION,
						binding + " was set to what " + source + " showed: the draft reads " + source + " and sets " + binding + " from it",
						List.of(Integer.valueOf(sequence)));
				return DraftSlot.fixed(variable(variable));
			}
		}
		return null;
	}

	/**
	 * Maps an {@code attach}: a {@code set} of a content input.
	 *
	 * @param call the call; never {@code null}
	 */
	private void attach(@Nonnull DraftCall call) {
		Map<String, Object> arguments = call.arguments();
		String binding = text(arguments.get(AgentToolNames.BINDING_KEY));
		if (binding == null) {
			return;
		}
		Map<String, Object> file = new LinkedHashMap<>(arguments);
		file.remove(AgentToolNames.CONVERSATION_KEY);
		file.remove(AgentToolNames.BINDING_KEY);
		int sequence = call.sequence();
		String conversation = call.conversation();
		DraftOp op = new DraftOp(DraftOp.SET, sequence, call.module(), call.document(), conversation)
						.attribute(DraftOp.BINDING, binding).slot(DraftOp.EXPRESSION, DraftSlot.typed(binding, TaskInputType.content, file, false));
		overwrite(conversation, "null#null#" + binding, op);
		add(op);
		decide(INPUT_DECISION,
				binding + " was given a file: the draft takes it as a content input (a run's caller sends the file); the session log kept only its name, type, size and hash",
				List.of(Integer.valueOf(sequence)));
	}

	/**
	 * Maps a {@code get}: dropped, unless a later call refers to its answer, when it is kept with a variable; a field
	 * the agent read is offered as an output.
	 *
	 * @param call the call; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 */
	private void get(@Nonnull DraftCall call, @Nonnull String frame) {
		String binding = text(call.arguments().get(AgentToolNames.BINDING_KEY));
		if (binding == null) {
			return;
		}
		Integer sequence = Integer.valueOf(call.sequence());
		String module = call.module();
		String document = call.document();
		if (referenced.contains(sequence)) {
			String variable = newVariable(binding);
			answerVariables.put(sequence, variable);
			add(new DraftOp(DraftOp.GET, sequence.intValue(), module, document, call.conversation())
					.attribute(DraftOp.BINDING, binding).attribute(DraftOp.VARIABLE, variable));
		}
		else if (! setByAgent.getOrDefault(frame, Set.of()).contains(binding)) {
			candidateOutputs.putIfAbsent(binding, new Candidate(document, sequence));
		}
	}

	/**
	 * Maps an {@code action}, {@code save}, {@code ok} or {@code delete}: confirmed by the agent, it needs the person
	 * to confirm the task instead, as a stored task may not confirm a confirmation text itself (P18).
	 *
	 * @param call the call; never {@code null}
	 * @param kind the statement; never {@code null}
	 * @return the statement; never {@code null}
	 */
	private @Nonnull DraftOp confirmable(@Nonnull DraftCall call, @Nonnull String kind) {
		if (Boolean.TRUE.equals(call.arguments().get(AgentToolNames.CONFIRMED_KEY))) {
			human = true;
			decide(CONFIRMED_DECISION,
					"The " + call.tool() + " confirmed the view's confirmation text: a saved task may not, so the task is confirmed " +
						"human, and whoever runs it confirms the run",
					List.of(Integer.valueOf(call.sequence())));
		}
		return boundary(call, kind);
	}

	/**
	 * Adds a statement after which a {@code set} of the conversation is no longer overwritten by a later one.
	 *
	 * @param call the call; never {@code null}
	 * @param kind the statement; never {@code null}
	 * @return the statement; never {@code null}
	 */
	private @Nonnull DraftOp boundary(@Nonnull DraftCall call, @Nonnull String kind) {
		String conversation = call.conversation();
		pendingSets.remove(String.valueOf(conversation));
		return add(new DraftOp(kind, call.sequence(), call.module(), call.document(), conversation));
	}

	/**
	 * Maps a {@code zoomIn}, {@code select} or {@code remove}, whose row, if any, is a row the task added. A
	 * {@code remove} with no grid and row removes the zoomed row from inside its zoom, which no statement does.
	 *
	 * @param call the call; never {@code null}
	 * @param tool its tool; never {@code null}
	 */
	private void row(@Nonnull DraftCall call, @Nonnull String tool) {
		Map<String, Object> arguments = call.arguments();
		Object row = arguments.get(AgentToolNames.ROW_KEY);
		String binding = text(arguments.get(AgentToolNames.BINDING_KEY));
		if (AgentToolNames.REMOVE.equals(tool) && ((row == null) || (binding == null))) {
			// a set before the remove is no longer overwritten by a later one, as after any other boundary
			pendingSets.remove(String.valueOf(call.conversation()));
			markUnresolved(call, "The remove of the zoomed row from inside its zoom has no task statement: " +
						"zoom out, then <remove binding row/> the row");
			return;
		}
		DraftSlot slot = null;
		if (row != null) {
			slot = rowSlot(row);
			if (slot == null) {
				markUnresolved(call, "A row the task did not add: loop over the grid's rows with " +
							"<forEach binding>, add the row in the task, or find the record with <find document> and <where> terms");
				return;
			}
		}
		DraftOp op = boundary(call, tool).attribute(DraftOp.BINDING, binding);
		if (slot != null) {
			op.slot(DraftOp.ROW, slot);
		}
	}

	/**
	 * Returns a row's value: the variable of the {@code add} that made it.
	 *
	 * @param row the row's bizId, or an {@link DraftCall#answerOf(int)} value; may be {@code null}
	 * @return the slot, or {@code null} when the task did not add it
	 */
	private @Nullable DraftSlot rowSlot(@Nullable Object row) {
		Integer sequence = DraftCall.answeredBy(row);
		String variable = (sequence == null) ? rowVariables.get(String.valueOf(row)) : answerVariables.get(sequence);
		return (variable == null) ? null : DraftSlot.fixed(variable(variable));
	}

	/**
	 * Maps an {@code add}, with a variable for the row it made when a later call names that row.
	 *
	 * @param call the call; never {@code null}
	 */
	private void add(@Nonnull DraftCall call) {
		String binding = text(call.arguments().get(AgentToolNames.BINDING_KEY));
		DraftOp op = boundary(call, DraftOp.ADD).attribute(DraftOp.BINDING, binding);
		Integer sequence = Integer.valueOf(call.sequence());
		String made = null;
		for (Map<String, Object> row : call.rows()) {
			if (row.get(Bean.DOCUMENT_ID) instanceof String bizId) {
				made = bizId;
			}
		}
		if ((made != null) || referenced.contains(sequence)) {
			String variable = newVariable(binding + "Row");
			op.attribute(DraftOp.VARIABLE, variable);
			answerVariables.put(sequence, variable);
			if (made != null) {
				rowVariables.put(made, variable);
			}
		}
	}

	/**
	 * Maps an {@code answer} the agent gave to a question a call of the conversation asked: the call it ran again. The
	 * log keeps a call that asked a question as a refused call, without the values it sent; for a task run, those are
	 * the inputs, so the {@code call} drafted has none of its own, which a decision says.
	 *
	 * @param call the {@code answer}; never {@code null}
	 * @param frame its frame's key; never {@code null}
	 */
	private void answer(@Nonnull DraftCall call, @Nonnull String frame) {
		String conversation = call.conversation();
		DraftCall question = asked.remove(String.valueOf(conversation));
		if (question == null) {
			return;
		}
		String tool = question.tool();
		int sequence = call.sequence();
		List<Integer> calls = List.of(Integer.valueOf(question.sequence()), Integer.valueOf(sequence));
		decide(QUESTION_DECISION,
				"The " + tool + " asked a question that the agent answered " + call.arguments().get(AgentToolNames.CODE_KEY) +
					": a run asks it again, of whoever runs the task",
				calls);
		DraftCall rerun = new DraftCall(sequence, call.answered(), conversation, call.openedFrom(), question.module(), question.document(),
										tool, question.arguments(), null, false, null, call.changes(), call.shown(), call.rows());
		map(rerun, tool, frame);
		if (AgentToolNames.RUN_TASK.equals(tool) || (surfacedModule(tool) != null)) {
			decide(CALL_INPUTS_DECISION,
					"The " + tool + " asked a question, so the session log kept none of the inputs sent to it: give the call each " +
						"input describeTask lists, as the session sent it",
					calls);
		}
	}

	/**
	 * Maps a {@code runTask}: a {@code call} of the task, each input given a candidate input of its value's type. A
	 * saved task may not call a saved task (decision 170), so a run of one cannot be drafted.
	 *
	 * @param call the call; never {@code null}
	 */
	private void runTask(@Nonnull DraftCall call) {
		Map<String, Object> arguments = call.arguments();
		String task = text(arguments.get(AgentToolNames.TASK_KEY));
		if ((task == null) || task.startsWith("saved:")) {
			markUnresolved(call, "A run of a saved task: a saved task may not call one, so do its steps here");
			return;
		}
		callTask(call, task, (arguments.get(AgentToolNames.INPUTS_KEY) instanceof Map<?, ?> inputs) ? inputs : Map.of());
	}

	/**
	 * Maps a run of a file task, by {@code runTask} or by its surfaced tool: a {@code call} of the task, each input
	 * given a candidate input of its value's type, {@code personal} when the task's input is bound to an attribute
	 * that is.
	 *
	 * @param call the call; never {@code null}
	 * @param task the task's key; never {@code null}
	 * @param inputs the inputs sent, by name; never {@code null}
	 */
	private void callTask(@Nonnull DraftCall call, @Nonnull String task, @Nonnull Map<?, ?> inputs) {
		int sequence = call.sequence();
		Set<String> personal = personalInputs(task);
		DraftOp op = add(new DraftOp(DraftOp.CALL_STATEMENT, sequence, null, null, null)).attribute(DraftOp.TASK, task);
		for (Map.Entry<?, ?> input : inputs.entrySet()) {
			String name = String.valueOf(input.getKey());
			Object value = input.getValue();
			op.slot(DraftOp.WITH + name, DraftSlot.typed(name, type(value), value, (personal != null) && personal.contains(name)));
		}
		decide(CALL_DECISION,
				"The session ran " + task + ": the draft calls it with its inputs as inputs, typed from the values sent; check each " +
					"against describeTask's" +
					((personal == null) ? "; the task's inputs could not be read, so none is marked personal: mark those that are" : ""),
				List.of(Integer.valueOf(sequence)));
	}

	/**
	 * Returns the names of a file task's inputs bound to an attribute that is {@code personal} or stricter.
	 *
	 * @param task the task's key, its module's name, a dot and its name, as every answered run's is (the catalogue finds
	 * 			no other, and a saved task's run never comes here); never {@code null}
	 * @return the names, or {@code null} when the task or one of its bound inputs does not resolve
	 */
	private @Nullable Set<String> personalInputs(@Nonnull String task) {
		int dot = task.indexOf('.');
		try {
			Module module = customer.getModule(task.substring(0, dot));
			TaskMetaData metaData = ProvidedRepositoryFactory.getNullSafe().getTask(customer, module, task.substring(dot + 1));
			if (metaData == null) {
				return null;
			}
			Set<String> result = new HashSet<>();
			for (TaskInput input : metaData.getInputs()) {
				String documentName = input.getDocument();
				String binding = input.getAttribute();
				if ((documentName != null) && (binding != null)) {
					String moduleName = input.getModule();
					Module documentModule = (moduleName == null) ? module : customer.getModule(moduleName);
					Document document = documentModule.getDocument(customer, documentName);
					Attribute attribute = Binder.getMetaDataForBinding(customer, documentModule, document, binding).getAttribute();
					if ((attribute != null) && isPersonal(attribute.getSensitivity())) {
						result.add(input.getName());
					}
				}
			}
			return result;
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// the call's decision says none is marked
			return null;
		}
	}

	/**
	 * Returns the input type of a value sent to a task.
	 *
	 * @param value the value, or {@code null}
	 * @return the type; never {@code null}
	 */
	private static @Nonnull TaskInputType type(@Nullable Object value) {
		if (value instanceof Boolean) {
			return TaskInputType.bool;
		}
		if ((value instanceof Integer) || (value instanceof Long)) {
			return TaskInputType.longInteger;
		}
		if (value instanceof Number) {
			return TaskInputType.decimal10;
		}
		if (value instanceof Map<?, ?>) {
			return TaskInputType.content;
		}
		return TaskInputType.text;
	}

	/**
	 * Maps an {@code endTask}: nothing, as the {@code call} stands for the run; a run the session discarded is a
	 * decision.
	 *
	 * @param call the call; never {@code null}
	 */
	private void endTask(@Nonnull DraftCall call) {
		if (Boolean.FALSE.equals(call.arguments().get(AgentToolNames.COMMIT_KEY))) {
			decide(DISCARDED_DECISION,
					"The session discarded a task run: if its call is in the draft, leave it out",
					List.of(Integer.valueOf(call.sequence())));
		}
	}

	/**
	 * Drops a {@code set} of the conversation that a later one overwrites before anything else happens there.
	 *
	 * @param conversation the conversation, or {@code null}
	 * @param key the binding's key, with its grid and row; never {@code null}
	 * @param op the later {@code set}; never {@code null}
	 */
	private void overwrite(@Nullable String conversation, @Nonnull String key, @Nonnull DraftOp op) {
		DraftOp earlier = pendingSets.computeIfAbsent(String.valueOf(conversation), k -> new HashMap<>()).put(key, op);
		if (earlier != null) {
			ops.remove(earlier);
			op.calls.addAll(0, earlier.calls);
		}
	}

	/**
	 * Resolves the attribute a {@code set} sets: on the call's document, or a cell's on its grid's element document.
	 *
	 * @param call the call; never {@code null}
	 * @param grid the cell's grid, or {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the attribute, or {@code null} when it does not resolve
	 */
	private @Nullable Target target(@Nonnull DraftCall call, @Nullable String grid, @Nonnull String binding) {
		String moduleName = call.module();
		String documentName = call.document();
		if ((moduleName == null) || (documentName == null)) {
			return null;
		}
		try {
			Module module = customer.getModule(moduleName);
			Document document = module.getDocument(customer, documentName);
			if (grid != null) {
				document = document.getRelatedDocument(customer, grid);
				module = customer.getModule(document.getOwningModuleName());
			}
			TargetMetaData target = Binder.getMetaDataForBinding(customer, module, document, binding);
			Attribute attribute = target.getAttribute();
			if (attribute == null) {
				return null;
			}
			Document owner = target.getDocument();
			return new Target(owner.getOwningModuleName(), owner.getName(), attribute.getName(), attribute.getAttributeType(), isPersonal(target, binding));
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			return null;
		}
	}

	/**
	 * The attribute a value sets.
	 *
	 * @param module the attribute's document's module; never {@code null}
	 * @param document the attribute's document; never {@code null}
	 * @param attribute the attribute; never {@code null}
	 * @param type its type; never {@code null}
	 * @param personal whether it, or for an association its document's business key, is {@code personal} or stricter
	 */
	private record Target(@Nonnull String module, @Nonnull String document, @Nonnull String attribute, @Nonnull AttributeType type, boolean personal) {
	}

	/**
	 * Where the application worked out a value offered as an output.
	 *
	 * @param document the call's document, or {@code null}
	 * @param sequence the call's sequence; never {@code null}
	 */
	private record Candidate(@Nullable String document, @Nonnull Integer sequence) {
	}

	/**
	 * Returns the slot of a list {@code find}'s value: an input bound to the column's attribute of the list's document,
	 * else of text, {@code personal} when what the column's binding reaches holds personal data (see
	 * {@link #isPersonal(TargetMetaData, String)}). A column that does not resolve is a decision, as its text input cannot be
	 * marked from metadata.
	 *
	 * @param querySequence the {@code query} call's sequence; never {@code null}
	 * @param module the list's module; never {@code null}
	 * @param driving the list's document; never {@code null}
	 * @param column the column's binding; never {@code null}
	 * @param value the session's value, or {@code null}
	 * @param personalKey whether the column holds the document's business key and that is {@code personal} or stricter,
	 * 			which makes the slot personal whatever its attribute is
	 * @return the slot; never {@code null}
	 */
	private @Nonnull DraftSlot slot(@Nonnull Integer querySequence,
									@Nonnull String module,
									@Nonnull String driving,
									@Nonnull String column,
									@Nullable Object value,
									boolean personalKey) {
		Attribute attribute;
		boolean personal;
		try {
			Module listModule = customer.getModule(module);
			TargetMetaData target = Binder.getMetaDataForBinding(customer, listModule, listModule.getDocument(customer, driving), column);
			attribute = target.getAttribute();
			personal = personalKey || isPersonal(target, column);
		}
		catch (MetaDataException e) {
			decide(COLUMN_DECISION,
					column + " is no binding of " + module + '.' + driving + " (" + e.getMessage() + "): the draft finds by it as a text " +
						"input that is not marked personal; check the find, and mark the input if its values are",
					List.of(querySequence));
			return DraftSlot.typed(column, TaskInputType.text, value, personalKey);
		}
		if ((attribute != null) && (column.indexOf('.') < 0) && (attribute.getAttributeType() != AttributeType.association)) {
			return DraftSlot.bound(module, driving, column, value, personal);
		}
		return DraftSlot.typed(column, TaskInputType.text, value, personal);
	}

	/**
	 * Indicates whether what a binding reaches holds personal data: an attribute that is {@code personal} or stricter, an
	 * association also when its document's business key is, as a lookup or a list column shows the record by that text,
	 * and {@code bizKey} when the business key of the document it belongs to is.
	 *
	 * @param target the binding's metadata; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return {@code true} if it does
	 * @throws MetaDataException if an association's document does not resolve
	 */
	private boolean isPersonal(@Nonnull TargetMetaData target, @Nonnull String binding) {
		Document owner = target.getDocument();
		Attribute attribute = target.getAttribute();
		if (attribute == null) {
			return Bean.BIZ_KEY.equals(binding.substring(binding.lastIndexOf('.') + 1)) && isPersonal(owner.getBizKeySensitity());
		}
		if (isPersonal(attribute.getSensitivity())) {
			return true;
		}
		return (attribute.getAttributeType() == AttributeType.association) &&
				isPersonal(owner.getRelatedDocument(customer, attribute.getName()).getBizKeySensitity());
	}

	/**
	 * Indicates whether a sensitivity is {@code personal} or stricter.
	 *
	 * @param sensitivity the sensitivity, or {@code null} for none
	 * @return {@code true} if it is
	 */
	private static boolean isPersonal(@Nullable Sensitivity sensitivity) {
		return (sensitivity != null) && (sensitivity.ordinal() >= Sensitivity.personal.ordinal());
	}

	/**
	 * Adds a statement.
	 *
	 * @param op the statement; never {@code null}
	 * @return it; never {@code null}
	 */
	private @Nonnull DraftOp add(@Nonnull DraftOp op) {
		ops.add(op);
		return op;
	}

	/**
	 * Adds a call the draft cannot carry, as an {@code <unresolved>} statement at its place and in the list.
	 *
	 * @param call the call; never {@code null}
	 * @param reason why; never {@code null}
	 */
	private void markUnresolved(@Nonnull DraftCall call, @Nonnull String reason) {
		markUnresolved(call.sequence(), call.conversation(), call.tool(), reason);
	}

	/**
	 * Adds a step the draft cannot carry, as an {@code <unresolved>} statement at its place and in the list.
	 *
	 * @param sequence the step's sequence
	 * @param conversation the step's conversation, or {@code null}
	 * @param step the step's tool or name; never {@code null}
	 * @param reason why; never {@code null}
	 */
	void markUnresolved(int sequence, @Nullable String conversation, @Nonnull String step, @Nonnull String reason) {
		unresolved.add(new DraftUnresolved(sequence, step, reason));
		add(new DraftOp(DraftOp.UNRESOLVED, sequence, null, null, conversation).attribute(DraftOp.STEP, step).attribute(DraftOp.REASON, reason));
	}

	/**
	 * Adds a decision.
	 *
	 * @param code its code; never {@code null}
	 * @param message its message; never {@code null}
	 * @param calls the steps it rests on; never {@code null}
	 */
	void decide(@Nonnull String code, @Nonnull String message, @Nonnull List<Integer> calls) {
		decisions.add(new DraftDecision(code, message, calls));
	}

	/**
	 * Returns a new variable's name, unique among the draft's variables and never {@linkplain #reserved reserved}.
	 *
	 * @param base the name to start from, a binding's last part taken if it is dotted; never {@code null}
	 * @return the name; never {@code null}
	 */
	@Nonnull String newVariable(@Nonnull String base) {
		return unique(base, variables);
	}

	/**
	 * Returns a name unique among others and never {@linkplain #reserved reserved}, and adds it to them: its
	 * {@linkplain #nameStart start}, else that suffixed {@code 2}, {@code 3} and so on. The reader's variables and the
	 * writer's inputs share the names taken, so neither takes the other's.
	 *
	 * @param base the name to start from, a binding's last part taken if it is dotted; never {@code null}
	 * @param names the names taken, which it is added to; never {@code null}
	 * @return the name; never {@code null}
	 */
	static @Nonnull String unique(@Nonnull String base, @Nonnull Set<String> names) {
		String start = nameStart(base);
		String result = start;
		int suffix = 2;
		while (! names.add(result)) {
			result = start + suffix++;
		}
		return result;
	}

	/**
	 * Returns where an input's or variable's name starts: a binding's last part, as a dotted binding is a property path
	 * and no name, and that suffixed {@code Value} if it is {@linkplain #reserved reserved}.
	 *
	 * @param base the name or binding to start from; never {@code null}
	 * @return the start; never {@code null}
	 */
	static @Nonnull String nameStart(@Nonnull String base) {
		String result = base.substring(base.lastIndexOf('.') + 1);
		return reserved(result) ? result + "Value" : result;
	}

	/**
	 * Indicates whether a task may not give an input or variable a name: the expression context's own names, and the
	 * fixed functions it would hide.
	 *
	 * @param name the name; never {@code null}
	 * @return {@code true} if it may not
	 */
	static boolean reserved(@Nonnull String name) {
		return TaskExpressionEvaluator.RESERVED_NAMES.contains(name) || TaskExpressionEvaluator.isFunctionName(name);
	}

	/**
	 * Returns the expression of a variable.
	 *
	 * @param name the variable; never {@code null}
	 * @return <code>{el:name}</code>; never {@code null}
	 */
	static @Nonnull String variable(@Nonnull String name) {
		return "{el:" + name + '}';
	}

	/**
	 * Returns a value if it is text.
	 *
	 * @param value the value, or {@code null}
	 * @return the text, or {@code null} for anything else
	 */
	static @Nullable String text(@Nullable Object value) {
		return (value instanceof String result) ? result : null;
	}

	/**
	 * Returns a name with its first letter in lower case.
	 *
	 * @param name the name; never {@code null}
	 * @return the name; never {@code null}
	 */
	static @Nonnull String lowerFirst(@Nonnull String name) {
		return name.isEmpty() ? name : Character.toLowerCase(name.charAt(0)) + name.substring(1);
	}

	/**
	 * Returns the distinct sequences of statements, in order.
	 *
	 * @param ops the statements; never {@code null}
	 * @return the sequences; never {@code null}
	 */
	static @Nonnull List<Integer> calls(@Nonnull List<DraftOp> ops) {
		Set<Integer> result = new LinkedHashSet<>();
		for (DraftOp op : ops) {
			result.addAll(op.calls);
		}
		return new ArrayList<>(result);
	}
}
