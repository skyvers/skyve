package org.skyve.impl.web.service.agent;

import static org.skyve.impl.web.service.agent.JsonSchemas.DESCRIPTION;
import static org.skyve.impl.web.service.agent.JsonSchemas.ITEMS;
import static org.skyve.impl.web.service.agent.JsonSchemas.MAX_ITEMS;
import static org.skyve.impl.web.service.agent.JsonSchemas.MAX_LENGTH;
import static org.skyve.impl.web.service.agent.JsonSchemas.MIN_LENGTH;
import static org.skyve.impl.web.service.agent.JsonSchemas.PROPERTIES;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_ARRAY;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_BOOLEAN;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_NULL;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_NUMBER;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_OBJECT;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_STRING;
import static org.skyve.impl.web.service.agent.JsonSchemas.array;
import static org.skyve.impl.web.service.agent.JsonSchemas.bool;
import static org.skyve.impl.web.service.agent.JsonSchemas.enumeration;
import static org.skyve.impl.web.service.agent.JsonSchemas.map;
import static org.skyve.impl.web.service.agent.JsonSchemas.object;
import static org.skyve.impl.web.service.agent.JsonSchemas.string;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.dialog.Question.Button;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskHold;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.view.ViewGuard.Display;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.controller.AgentPolicy;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent service's tool registry: the six read tools, the nineteen conversation tools,
 * {@value AgentToolNames#RUN_TASK}, {@value AgentToolNames#END_TASK} and {@value AgentToolNames#DRAFT_TASK}, then, for
 * a principal with the {@code write} scope, the tools of the file tasks surfaced to them ({@link SurfacedTasks}), with
 * their JSON Schemas and MCP annotations, the instructions a transport gives an agent, and the reading of a call's
 * arguments, which refuses anything a tool's input schema does not allow.
 *
 * <p>Every tool carries annotations, hints for a client that no check of the service reads: the tools that change
 * nothing are read-only; the others say whether they may overwrite or remove what is there (destructive) and whether
 * they reach past this application (open world: an action, and what runs one again or runs a task). A conversation
 * tool's hints are of the tool itself; the handlers and Bizlet code a call runs are the application's.
 *
 * <p>Threading: thread-safe; the fixed tools are built once, a surfaced task's on each listing or lookup, and their
 * schemas are unmodifiable all the way down.
 */
final class AgentTools {
	/**
	 * The annotations of a tool that changes nothing and reads only this application; also of a surfaced task whose
	 * effect is {@code reads} and whose steps run no view handler's server action ({@link SurfacedTasks#annotations}).
	 */
	static final AgentToolAnnotations READ_ONLY = new AgentToolAnnotations(Boolean.TRUE, null, null, Boolean.FALSE);
	/**
	 * The annotations of a conversation tool that only adds or moves: opens a record, zooms in or adds a row, none of
	 * which overwrites a value or removes a row, and none twice to no further effect; also
	 * {@value AgentToolNames#DRAFT_TASK}, which saves nothing, and a surfaced task whose effect is {@code creates}.
	 */
	static final AgentToolAnnotations ADDITIVE = new AgentToolAnnotations(Boolean.FALSE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE);
	/**
	 * The annotations of a tool that may overwrite or remove what is there, in this application only: sets, saves,
	 * deletes, removes a row, attaches a file or discards what was not saved, or selects a row or zooms out, which run
	 * the view's handlers and so may set values and run server actions as setting does; none is idempotent, as each,
	 * made again after a list grid's record went back to the record below, acts on that record. Also a surfaced task
	 * whose effect is {@code updates} or {@code deletes}, or {@code reads} with steps that run a view handler's server
	 * action.
	 */
	static final AgentToolAnnotations DESTRUCTIVE = new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE);
	/**
	 * The annotations of a tool whose effect is what it runs, which may reach past this application: an action (a
	 * task's effect is {@code external} for an action whose policy is {@code human}), the call an answer runs again,
	 * and a task run; also a surfaced task whose effect is {@code external}.
	 */
	static final AgentToolAnnotations OPEN_WORLD = new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.TRUE);
	/**
	 * What a filter's {@code notEquals} lists, which an agent would not assume: the {@value AgentToolNames#QUERY} and
	 * {@value AgentToolNames#ROWS} descriptions and the filter's operator say it.
	 */
	private static final String NOT_EQUALS_NOTE = "notEquals also lists the rows with no value, as the list grids do; add " +
													"a notNull term to leave them out.";
	/** The kinds of display widget an observation lists, as the view's XML names them. */
	private static final List<String> DISPLAY_KINDS = Arrays.stream(Display.Kind.values()).map(Display.Kind::getName).toList();
	/** The codes of every button a question can have. */
	private static final List<String> BUTTON_CODES = Arrays.stream(Button.values()).map(Button::name).toList();

	/**
	 * What a transport tells an agent about this server, in {@code initialize} and {@code server/discover}.
	 */
	static final String INSTRUCTIONS = "This is a Skyve application. Everything here runs as the user who issued your " +
										"token, with that user's permissions and data: you see what they can see, or " +
										"less, and with a read token you change nothing. Start with describeSystem " +
										"for the modules, lists, edit items and documents you can reach, use " +
										"describeDocument for " +
										"a document's attributes " +
										"and the lists over it, and searchMetadata to find one by name. Read rows with " +
										"query, a page at a time: start at 0, and ask for the next page from start + " +
										"limit while more is true. Filter and sort only on a list's own columns marked " +
										"filterable or sortable; a list marked unsupported cannot be queried. Values are " +
										"typed: decimals are numbers at their type's scale, dates are yyyy-MM-dd, times " +
										"HH:mm:ss, date-times and timestamps yyyy-MM-ddTHH:mm:ss, enumerations their " +
										"codes, and associations the related record's bizId. A refusal of notFound also " +
										"means that the thing is not yours to see. With a write token you can also " +
										"work on records through their views, as the user would in a browser: open a " +
										"record (new, or by bizId) to start a conversation, then pass the c of the latest " +
										"answer to each call on it. Observe shows the fields you can see, with their " +
										"labels, help, options and whether they are disabled, and the actions you can " +
										"run, and its grids with their columns and first rows. Set fields, several at " +
										"once in order if you like; for a lookup, call find first and set the bizId of " +
										"one of its rows (its text is matched as the database matches text, so case may " +
										"matter); set an inline grid's cell with grid and row. Rows are named by bizId. " +
										"Add a row to a grid, zoomIn on a row (or on a lookup or association), fill it in, " +
										"then zoomOut, which checks it and runs the view's handlers; zoom shows where you " +
										"are. A list grid's zoomIn or add may answer another conversation, with openedFrom " +
										"naming this one, which stays open. Use rows for more rows of a grid than the " +
										"observation shows. An action, save, ok or delete whose observation shows confirm " +
										"text needs confirmed: true, once you have checked that the user wants it. A " +
										"delete, and an action whose policy is human, then need the person themselves: " +
										"if they cannot be asked, tell them to do it in Skyve. An action whose policy is " +
										"never cannot be run by any agent (notForAgents): tell the user it is there for " +
										"them to run in Skyve. A content or image field's value is its file's fileName, " +
										"contentType and size, or null: attach a file to it (its base64, within the " +
										"upload limits the user has in a browser), clear it by setting null, and " +
										"download its file (at most 1 MiB). A signature is for the person to give. " +
										"Download, upload, report, print and BizPort actions, and background tasks, are " +
										"not available to agents yet. Save " +
										"and ok (which also ends the conversation) work at the record, not zoomed in. " +
										"Call cancel when you are done with a conversation, as each token keeps at most " +
										AgentConversations.MAX_PER_PRINCIPAL + " open, forgetting the oldest. A refusal " +
										"of notOnView also means that the field is not yours to see, and " +
										"conversationEnded that you must open the record again. A call whose " +
										"application code asks a question is refused questionPending with the " +
										"question (pendingQuestion: its message and buttons); nothing it did in the " +
										"database is kept, but work it started outside its transaction before it asked " +
										"(such as asynchronous work, mail or calls to other systems) is not undone and " +
										"runs again with the answer. " +
										"Ask your user, and do not guess: then answer with the button they chose, " +
										"which runs the call again. Until then only observe, get, find, rows, download, " +
										"answer and cancel work on the conversation. Before you drive views for a " +
										"job, look for a task that does it: describeSystem lists some, and " +
										"searchTasks finds them by text, module or effect. Call describeTask for its " +
										"inputs and outputs before runTask, which runs every step in one call as you " +
										"would, with your permissions, and answers the outputs and the records saved. " +
										"A run that fails answers taskFailed with the step and its refusal; what it " +
										"saved before then stays saved, listed in the detail's saved, and the records " +
										"it opened are closed. A run can wait: it asks a question (questionPending, " +
										"with the question's options) that you put to your user and answer with " +
										"answer, giving the question's id and the code they chose and no c; or it " +
										"needs the person's own confirmation (humanConfirmationRequired), which only " +
										"they can give. A task whose confirm is preview stops before it commits " +
										"anything and answers status previewed with its pending changes and the c of " +
										"its record: check them, make any edits your user wants there with the " +
										"ordinary tools (observe with changes: true shows what would be committed), " +
										"then call endTask with commit true to run the rest, or false to discard it. " +
										"A wait ends after " + TaskRuns.WAIT_MINUTES + " minutes and a preview after " +
										TaskRuns.PREVIEW_MINUTES + ", or sooner if one of the run's records is closed " +
										"(taskEnded); a token has at most " + TaskRuns.MAX_RUNS + " task runs at once, " +
										"and endTask with commit false ends one that waits. A tool named " +
										"<module>_<Task> is a task of its own: call it with the task's inputs as its " +
										"arguments, and it answers, waits, previews and fails as runTask does. When your user wants " +
										"something you did by hand done again, call draftTask after it, show them " +
										"its decisions, and refine the XML with them: replace each unresolved element, " +
										"settle each decision, then save it as an admin Task through the conversation " +
										"tools (open admin.Task new, set module, name and xml, save). It is yours " +
										"alone until your user shares it, which they do themselves.";

	/**
	 * The tools, in the order they are listed: the read tools, the conversation tools, then
	 * {@value AgentToolNames#RUN_TASK}, {@value AgentToolNames#END_TASK} and {@value AgentToolNames#DRAFT_TASK}.
	 */
	private static final List<AgentTool> TOOLS = tools();

	/**
	 * Prevents instances: the registry is static.
	 */
	private AgentTools() {
	}

	/**
	 * Builds the tools, in the order they are listed: the six read tools, the nineteen conversation tools, then
	 * {@value AgentToolNames#RUN_TASK}, {@value AgentToolNames#END_TASK} and {@value AgentToolNames#DRAFT_TASK}.
	 *
	 * @return the tools, unmodifiable; never {@code null}
	 */
	private static @Nonnull List<AgentTool> tools() {
		List<AgentTool> result = new ArrayList<>(conversationTools(List.of(describeSystem(),
																			describeDocument(),
																			searchMetadata(),
																			query(),
																			searchTasks(),
																			describeTask())));
		result.add(runTask());
		result.add(endTask());
		result.add(draftTask());
		return List.copyOf(result);
	}

	/**
	 * Returns the tools a principal may call, in a fixed order: the fixed tools of its scopes, then, with the
	 * {@code write} scope, the tools of the file tasks surfaced to its user ({@link SurfacedTasks#tools}), so that the
	 * list follows the user's roles and the customer's overrides.
	 *
	 * <p>Complexity: O(t) time in the fixed tools, plus, with the {@code write} scope, {@link SurfacedTasks#tools}'s.
	 *
	 * @param principal the agent; never {@code null}
	 * @return a new list of the tools whose scope the principal has; never {@code null}
	 */
	static @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
		Set<AgentScope> scopes = principal.scopes();
		List<AgentTool> result = new ArrayList<>(TOOLS.size());
		for (AgentTool tool : TOOLS) {
			if (scopes.contains(tool.scope())) {
				result.add(tool);
			}
		}
		if (scopes.contains(AgentScope.write)) {
			result.addAll(SurfacedTasks.tools(principal.user()));
		}
		return result;
	}

	/**
	 * Returns the tool of a name that a principal may see: the tool {@code DefaultAgentService.gate} runs a call by. A
	 * surfaced task's name ({@link SurfacedTasks#isSurfaced(String)}) is found only for a principal with the
	 * {@code write} scope whose {@link #tools(AgentPrincipal)} lists it; any other name is a fixed tool's, whose scope
	 * the gate checks.
	 *
	 * <p>Complexity: O(t) time in the fixed tools, or {@link SurfacedTasks#tool}'s for a surfaced task's name.
	 *
	 * @param principal the agent; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @return the tool, or {@code null} if the principal has none of that name
	 */
	static @Nullable AgentTool tool(@Nonnull AgentPrincipal principal, @Nonnull String name) {
		if (SurfacedTasks.isSurfaced(name)) {
			return principal.scopes().contains(AgentScope.write) ? SurfacedTasks.tool(principal.user(), name) : null;
		}
		return tool(name);
	}

	/**
	 * Returns the tool of a name.
	 *
	 * @param name the tool's name; never {@code null}
	 * @return the tool, or {@code null} if there is none of that name
	 */
	static @Nullable AgentTool tool(@Nonnull String name) {
		for (AgentTool tool : TOOLS) {
			if (tool.name().equals(name)) {
				return tool;
			}
		}
		return null;
	}

	/**
	 * Refuses arguments that a tool does not take.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param names the arguments the tool takes; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} naming the first argument the tool does not take
	 */
	static void refuseOtherArguments(@Nonnull Map<String, Object> arguments, @Nonnull String... names) {
		List<String> allowed = List.of(names);
		for (String argument : arguments.keySet()) {
			if (! allowed.contains(argument)) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "There is no argument " + argument);
			}
		}
	}

	/**
	 * Reads a string argument that must be given.
	 *
	 * @param arguments the arguments or a filter or sort term; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @return the string; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the argument is not given (or is JSON {@code null}), or
	 * 			is not a string
	 */
	static @Nonnull String requiredString(@Nonnull Map<String, Object> arguments, @Nonnull String name) {
		String result = optionalString(arguments, name);
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument " + name + " is required");
		}
		return result;
	}

	/**
	 * Reads a string argument that may be left out.
	 *
	 * @param arguments the arguments or a filter or sort term; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @return the string, or {@code null} if it is not given (or is JSON {@code null})
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the argument is not a string
	 */
	static @Nullable String optionalString(@Nonnull Map<String, Object> arguments, @Nonnull String name) {
		Object value = arguments.get(name);
		if ((value == null) || (value instanceof String)) {
			return (String) value;
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument " + name + " must be a string");
	}

	/**
	 * Reads a boolean argument that may be left out.
	 *
	 * @param arguments the arguments; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @return the boolean, or {@code false} if it is not given (or is JSON {@code null})
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the argument is not a boolean
	 */
	static boolean optionalBoolean(@Nonnull Map<String, Object> arguments, @Nonnull String name) {
		Object value = arguments.get(name);
		if (value == null) {
			return false;
		}
		if (value instanceof Boolean result) {
			return result.booleanValue();
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument " + name + " must be true or false");
	}

	/**
	 * Reads an optional whole-number argument within a range.
	 *
	 * @param arguments the arguments; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @param defaultValue the value when the argument is not given (or is JSON {@code null})
	 * @param min the smallest value allowed
	 * @param max the largest value allowed
	 * @return the value; from {@code min} to {@code max}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the argument is not a JSON integer from {@code min} to
	 * 			{@code max}
	 */
	static int integer(@Nonnull Map<String, Object> arguments, @Nonnull String name, int defaultValue, int min, int max) {
		Object value = arguments.get(name);
		if (value == null) {
			return defaultValue;
		}
		if ((value instanceof Long) || (value instanceof Integer)) {
			long result = ((Number) value).longValue();
			if ((result >= min) && (result <= max)) {
				return (int) result;
			}
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument " + name + " must be a whole number from " + min + " to " + max);
	}

	/**
	 * Builds the {@value AgentToolNames#DESCRIBE_SYSTEM} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool describeSystem() {
		Map<String, Object> list = object(map(AgentToolNames.QUERY_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.MODEL_KEY, string(), AgentToolNames.TITLE_KEY, string(),
												AgentToolNames.MODULE_KEY, string(), AgentToolNames.PATH_KEY, string()),
											AgentToolNames.TITLE_KEY, AgentToolNames.MODULE_KEY);
		Map<String, Object> edit = object(map(AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.MODULE_KEY, string(), AgentToolNames.PATH_KEY, string()),
											AgentToolNames.DOCUMENT_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.MODULE_KEY);
		Map<String, Object> document = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.NAME_KEY, string(), AgentToolNames.SINGULAR_ALIAS_KEY, string(),
													AgentToolNames.PLURAL_ALIAS_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string()),
												AgentToolNames.MODULE_KEY, AgentToolNames.NAME_KEY, AgentToolNames.SINGULAR_ALIAS_KEY, AgentToolNames.PLURAL_ALIAS_KEY);
		Map<String, Object> module = object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.TITLE_KEY, string(),
												AgentToolNames.LISTS_KEY, array(list), AgentToolNames.EDITS_KEY, array(edit), AgentToolNames.DOCUMENTS_KEY, array(document)),
											AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.LISTS_KEY, AgentToolNames.EDITS_KEY, AgentToolNames.DOCUMENTS_KEY);
		Map<String, Object> task = object(map(AgentToolNames.TASK_KEY, string(), AgentToolNames.SUMMARY_KEY, string()), AgentToolNames.TASK_KEY, AgentToolNames.SUMMARY_KEY);
		Map<String, Object> tasks = array(task);
		tasks.put(MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_SYSTEM_TASKS));
		Map<String, Object> output = object(map(AgentToolNames.APPLICATION_KEY, string(), AgentToolNames.CUSTOMER_KEY, string(),
												AgentToolNames.USER_KEY, object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.CONTACT_NAME_KEY, string()), AgentToolNames.NAME_KEY),
												AgentToolNames.MODULES_KEY, array(module), AgentToolNames.TASKS_KEY, tasks, AgentToolNames.INSTRUCTIONS_KEY, string(),
												AgentToolNames.EXPRESSIONS_KEY, string(), AgentToolNames.EXPRESSION_LISTS_KEY, expressionLists()),
											AgentToolNames.CUSTOMER_KEY, AgentToolNames.USER_KEY, AgentToolNames.MODULES_KEY, AgentToolNames.TASKS_KEY, AgentToolNames.INSTRUCTIONS_KEY,
											AgentToolNames.EXPRESSIONS_KEY);
		return new AgentTool(AgentToolNames.DESCRIBE_SYSTEM,
								"Describe the system",
								"Lists the modules you can reach, in menu order, each with the lists (queries, " +
									"document lists and list models, which query reads) and the edit items (a document " +
									"to open) its menu offers, and the documents you can read; up to " + AgentToolNames.MAX_SYSTEM_TASKS +
									" of the tasks you can run (searchTasks finds the rest); and how to write expressions " +
									"Skyve accepts. With " + AgentToolNames.EXPRESSION_LISTS_KEY + ": true, also every " +
									"expression function, the methods allowed on each type and the refused forms, as the " +
									"resource " + ExpressionGuide.URI + " gives them. Start here.",
								freeze(object(map(AgentToolNames.EXPRESSION_LISTS_KEY, bool()))),
								freeze(output),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Returns the schema of the expression guide's full lists ({@link ExpressionGuide#lists}).
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> expressionLists() {
		Map<String, Object> function = object(map(ExpressionGuide.NAME_KEY, string(), ExpressionGuide.SIGNATURES_KEY, array(string())),
												ExpressionGuide.NAME_KEY, ExpressionGuide.SIGNATURES_KEY);
		Map<String, Object> type = object(map(ExpressionGuide.TYPE_KEY, string(), ExpressionGuide.METHODS_KEY, array(string())),
											ExpressionGuide.TYPE_KEY, ExpressionGuide.METHODS_KEY);
		Map<String, Object> problem = object(map(ExpressionGuide.RULE_KEY, string(), ExpressionGuide.MESSAGE_KEY, string(), ExpressionGuide.REPLACEMENT_KEY, string()),
												ExpressionGuide.RULE_KEY, ExpressionGuide.MESSAGE_KEY);
		Map<String, Object> checkedIn = enumeration(List.of(ExpressionGuide.IN_A_TASK, ExpressionGuide.IN_STORED_TEXT));
		Map<String, Object> refused = object(map(ExpressionGuide.EXPRESSION_KEY, string(), ExpressionGuide.CHECKED_IN_KEY, checkedIn, ExpressionGuide.PROBLEMS_KEY, array(problem)),
												ExpressionGuide.EXPRESSION_KEY, ExpressionGuide.CHECKED_IN_KEY, ExpressionGuide.PROBLEMS_KEY);
		return object(map(ExpressionGuide.FUNCTIONS_KEY, array(function),
							ExpressionGuide.TYPES_KEY, array(type),
							ExpressionGuide.ALLOWED_METHODS_KEY, array(string()),
							ExpressionGuide.REFUSED_KEY, array(refused)),
						ExpressionGuide.FUNCTIONS_KEY, ExpressionGuide.TYPES_KEY, ExpressionGuide.ALLOWED_METHODS_KEY, ExpressionGuide.REFUSED_KEY);
	}

	/**
	 * Builds the {@value AgentToolNames#DESCRIBE_DOCUMENT} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool describeDocument() {
		Map<String, Object> value = object(map(AgentToolNames.CODE_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string()), AgentToolNames.CODE_KEY, AgentToolNames.DESCRIPTION_KEY);
		Map<String, Object> attribute = object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.DISPLAY_NAME_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string(),
													AgentToolNames.TYPE_KEY, string(), AgentToolNames.REQUIRED_KEY, bool(), AgentToolNames.LENGTH_KEY, JsonSchemas.integer(),
													AgentToolNames.SCALE_KEY, JsonSchemas.integer(), AgentToolNames.VALUES_KEY, array(value),
													AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.MODULE_KEY, string()),
												AgentToolNames.NAME_KEY, AgentToolNames.DISPLAY_NAME_KEY, AgentToolNames.TYPE_KEY, AgentToolNames.REQUIRED_KEY);
		Map<String, Object> query = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.QUERY_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(),
												AgentToolNames.DESCRIPTION_KEY, string(), AgentToolNames.UNSUPPORTED_KEY, string(),
												AgentToolNames.COLUMNS_KEY, array(column())),
											AgentToolNames.MODULE_KEY, AgentToolNames.COLUMNS_KEY);
		Map<String, Object> output = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.SINGULAR_ALIAS_KEY, string(),
												AgentToolNames.PLURAL_ALIAS_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string(), Bean.BIZ_KEY, string(),
												AgentToolNames.ATTRIBUTES_KEY, array(attribute), AgentToolNames.QUERIES_KEY, array(query)),
											AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.SINGULAR_ALIAS_KEY, AgentToolNames.PLURAL_ALIAS_KEY, AgentToolNames.ATTRIBUTES_KEY, AgentToolNames.QUERIES_KEY);
		return new AgentTool(AgentToolNames.DESCRIBE_DOCUMENT,
								"Describe a document",
								"Describes a document you can read: its attributes with their Skyve types, required " +
									"flags, lengths, enumeration values and related documents, and the lists over it " +
									"you can reach, with their columns; a list that cannot be queried says why.",
								freeze(object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string()), AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY)),
								freeze(output),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Builds the {@value AgentToolNames#SEARCH_METADATA} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool searchMetadata() {
		Map<String, Object> hit = object(map(AgentToolNames.KIND_KEY, enumeration(List.of(AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.QUERY_KEY, AgentToolNames.ATTRIBUTE_KIND)),
												AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.NAME_KEY, string(),
												AgentToolNames.TITLE_KEY, string()),
											AgentToolNames.KIND_KEY, AgentToolNames.MODULE_KEY, AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY);
		Map<String, Object> text = string();
		text.put(MIN_LENGTH, Integer.valueOf(AgentToolNames.MIN_SEARCH_TEXT));
		text.put(MAX_LENGTH, Integer.valueOf(AgentToolNames.MAX_SEARCH_TEXT));
		return new AgentTool(AgentToolNames.SEARCH_METADATA,
								"Search the metadata",
								"Finds the modules, documents, lists and attributes you can see whose names, titles, " +
									"aliases or descriptions contain some text, ignoring case: modules first, then " +
									"documents, lists and attributes.",
								freeze(object(map(AgentToolNames.TEXT_KEY, text, AgentToolNames.LIMIT_KEY, JsonSchemas.integer(1, AgentToolNames.MAX_SEARCH_LIMIT)), AgentToolNames.TEXT_KEY)),
								freeze(object(map(AgentToolNames.HITS_KEY, array(hit)), AgentToolNames.HITS_KEY)),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Builds the {@value AgentToolNames#QUERY} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool query() {
		Map<String, Object> input = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.QUERY_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.MODEL_KEY, string(),
												AgentToolNames.FILTER_KEY, filters(), AgentToolNames.SORT_KEY, sorts(),
												AgentToolNames.START_KEY, JsonSchemas.integer(0, Integer.MAX_VALUE),
												AgentToolNames.LIMIT_KEY, JsonSchemas.integer(1, AgentToolNames.MAX_QUERY_LIMIT)),
											AgentToolNames.MODULE_KEY);
		Map<String, Object> row = object(map(Bean.DOCUMENT_ID, string(), Bean.BIZ_KEY, string(), AgentToolNames.VALUES_KEY, map(TYPE, TYPE_OBJECT)),
											Bean.DOCUMENT_ID, AgentToolNames.VALUES_KEY);
		Map<String, Object> output = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.QUERY_KEY, string(), AgentToolNames.MODEL_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(),
												AgentToolNames.COLUMNS_KEY, array(column()), AgentToolNames.ROWS_KEY, array(row),
												AgentToolNames.START_KEY, JsonSchemas.integer(), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(), AgentToolNames.TOTAL_ROWS_KEY, JsonSchemas.integer(),
												AgentToolNames.MORE_KEY, bool()),
											AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.COLUMNS_KEY, AgentToolNames.ROWS_KEY, AgentToolNames.START_KEY, AgentToolNames.LIMIT_KEY, AgentToolNames.TOTAL_ROWS_KEY, AgentToolNames.MORE_KEY);
		return new AgentTool(AgentToolNames.QUERY,
								"Query a list",
								"Reads a page of rows of a list you can reach: a query by its name, a document's " +
									"default list by the document's name, or a document's list model by the document's " +
									"and the model's names, as a list item of the module's menu names it (give one of " +
									"query and document; model only with document); a model only a view's grid lists is " +
									"read with rows in a conversation. Filters (all must match) and sorts may name only the list's " +
									"filterable and sortable columns; a date (yyyy-MM-dd) on a dateTime or timestamp " +
									"column compares with that whole day; " + NOT_EQUALS_NOTE + " Rows come as the list shows them, with your " +
									"data permissions applied, in a total order: the list's sort, then bizId; a model's " +
									"in its own order, which may not be stable.",
								freeze(input),
								freeze(output),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Builds the {@value AgentToolNames#SEARCH_TASKS} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool searchTasks() {
		Map<String, Object> text = string();
		text.put(MIN_LENGTH, Integer.valueOf(AgentToolNames.MIN_SEARCH_TEXT));
		text.put(MAX_LENGTH, Integer.valueOf(AgentToolNames.MAX_SEARCH_TEXT));
		Map<String, Object> input = object(map(AgentToolNames.TEXT_KEY, text, AgentToolNames.MODULE_KEY, string(), AgentToolNames.EFFECT_KEY, enumeration(AgentTasks.effectNames()),
												AgentToolNames.START_KEY, JsonSchemas.integer(0, Integer.MAX_VALUE), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(1, AgentToolNames.MAX_TASKS_LIMIT)));
		Map<String, Object> task = object(map(AgentToolNames.TASK_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.SUMMARY_KEY, string(),
												AgentToolNames.STORE_KEY, enumeration(names(TaskStore.values())), AgentToolNames.OWNER_KEY, string(),
												AgentToolNames.EFFECT_KEY, enumeration(AgentTasks.effectNames()),
												AgentToolNames.CONFIRM_KEY, enumeration(names(TaskConfirm.values())), AgentToolNames.INVALID_KEY, bool()),
											AgentToolNames.TASK_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.SUMMARY_KEY, AgentToolNames.STORE_KEY, AgentToolNames.EFFECT_KEY, AgentToolNames.CONFIRM_KEY);
		Map<String, Object> output = object(map(AgentToolNames.TASKS_KEY, array(task), AgentToolNames.START_KEY, JsonSchemas.integer(), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(),
												AgentToolNames.TOTAL_TASKS_KEY, JsonSchemas.integer(), AgentToolNames.MORE_KEY, bool()),
											AgentToolNames.TASKS_KEY, AgentToolNames.START_KEY, AgentToolNames.LIMIT_KEY, AgentToolNames.TOTAL_TASKS_KEY, AgentToolNames.MORE_KEY);
		return new AgentTool(AgentToolNames.SEARCH_TASKS,
								"Search the tasks",
								"Finds the tasks you can run, a page at a time: those whose title or description contains " +
									"some text (ignoring case), of a module, or whose effect is at most one of reads, " +
									"creates, updates, deletes and external, in that order. A task does a whole job " +
									"through the views, as you would step by step. A task that cannot be loaded (its file or " +
									"saved definition cannot be read, or its module or document has gone) is listed with " +
									"invalid true; describeTask gives its error.",
								freeze(input),
								freeze(output),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Builds the {@value AgentToolNames#DESCRIBE_TASK} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool describeTask() {
		Map<String, Object> hold = object(map(AgentToolNames.KIND_KEY, enumeration(names(TaskHold.Kind.values())), AgentToolNames.NAME_KEY, string()),
											AgentToolNames.KIND_KEY, AgentToolNames.NAME_KEY);
		Map<String, Object> problem = object(map(AgentToolNames.PATH_KEY, string(), AgentToolNames.CODE_KEY, string(), AgentToolNames.MESSAGE_KEY, string()),
												AgentToolNames.PATH_KEY, AgentToolNames.CODE_KEY, AgentToolNames.MESSAGE_KEY);
		Map<String, Object> output = object(map(AgentToolNames.TASK_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string(),
												AgentToolNames.EXAMPLES_KEY, array(string()), AgentToolNames.STORE_KEY, enumeration(names(TaskStore.values())),
												AgentToolNames.OWNER_KEY, string(), AgentToolNames.EFFECT_KEY, enumeration(AgentTasks.effectNames()), AgentToolNames.CONFIRM_KEY, enumeration(names(TaskConfirm.values())),
												AgentToolNames.INPUTS_KEY, map(TYPE, TYPE_OBJECT), AgentToolNames.OUTPUTS_KEY, map(TYPE, TYPE_OBJECT),
												AgentToolNames.CONFIRMS_KEY, array(string()), AgentToolNames.HOLDS_KEY, array(hold),
												AgentToolNames.SCANNED_KEY, map(TYPE, TYPE_BOOLEAN), AgentToolNames.INVALID_KEY, array(problem)),
											AgentToolNames.TASK_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.DESCRIPTION_KEY, AgentToolNames.EXAMPLES_KEY, AgentToolNames.STORE_KEY,
											AgentToolNames.EFFECT_KEY, AgentToolNames.CONFIRM_KEY, AgentToolNames.INPUTS_KEY, AgentToolNames.OUTPUTS_KEY, AgentToolNames.CONFIRMS_KEY,
											AgentToolNames.HOLDS_KEY, AgentToolNames.SCANNED_KEY);
		return new AgentTool(AgentToolNames.DESCRIBE_TASK,
								"Describe a task",
								"Describes a task you can run: what it does, examples, its inputs and outputs as JSON " +
									"Schema (each with an x-skyve object giving its Skyve type, domain and document), the " +
									"confirm texts its steps meet and what they would hold for the person (scanned is false " +
									"for a Java task, whose steps cannot be read, so its lists say nothing); a task that " +
									"is not valid lists its problems under invalid, and cannot run. x-skyve is Skyve's own " +
									"keyword: a client compiling these schemas with Ajv's strict mode must register it " +
									"(addKeyword) or compile them non-strict.",
								freeze(object(map(AgentToolNames.TASK_KEY, string()), AgentToolNames.TASK_KEY)),
								freeze(output),
								AgentScope.read,
								READ_ONLY);
	}

	/**
	 * Builds the {@value AgentToolNames#RUN_TASK} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool runTask() {
		return write(AgentToolNames.RUN_TASK,
						"Run a task",
						"Runs a task you can run with its inputs, as describeTask gives them, in one call: each step " +
							"as you would make it through the views, with your permissions. Answers the run's id, its " +
							"outputs and the records it saved. A step refused fails the run taskFailed, with the step " +
							"and the refusal; records saved before it stay saved, and every record the run opened is " +
							"closed. taskInvalid: the task is not valid; taskExpression: one of its expressions failed; " +
							"taskLimit: it went over the run's limits. Every failure after the run starts has the run's " +
							"id and saved (the records saved so far, which stay saved) in its detail: check them before " +
							"running it again. A run that asks a question is refused questionPending: answer it with " +
							"answer (its id and a code, no c). A run that needs the person's confirmation is refused " +
							"humanConfirmationRequired. A task whose confirm is preview answers status previewed, its " +
							"pending changes, the step it stopped before and the c of its record: end it with endTask.",
						object(map(AgentToolNames.TASK_KEY, string(), AgentToolNames.INPUTS_KEY, map(TYPE, TYPE_OBJECT)), AgentToolNames.TASK_KEY),
						ran(List.of(AgentToolNames.DONE_STATUS, AgentToolNames.PREVIEWED_STATUS)),
						OPEN_WORLD);
	}

	/**
	 * Builds the {@value AgentToolNames#END_TASK} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool endTask() {
		return write(AgentToolNames.END_TASK,
						"End a task run",
						"Ends a task run: commit true runs the rest of a run that runTask previewed from the step it " +
							"stopped before, with any edits you made to its records since, and answers as runTask " +
							"does (a run that is not at a preview is a badRequest); commit false discards a run that " +
							"waits, previewed or waiting for an answer or your user's confirmation, saving nothing " +
							"more, and answers status discarded with the records it saved before it waited. A run " +
							"that has expired, or one of whose records was closed, is refused taskEnded.",
						object(map(AgentToolNames.RUN_KEY, string(), AgentToolNames.COMMIT_KEY, bool()), AgentToolNames.RUN_KEY, AgentToolNames.COMMIT_KEY),
						ran(List.of(AgentToolNames.DONE_STATUS, AgentToolNames.PREVIEWED_STATUS, AgentToolNames.DISCARDED_STATUS)),
						OPEN_WORLD);
	}

	/**
	 * Builds the {@value AgentToolNames#DRAFT_TASK} tool. It saves nothing: it reads the principal's own session log, and
	 * its preview replay check opens throwaway conversations of the principal's (whose calls the log keeps nothing of,
	 * but which count against the user's steps per minute), so it is not read-only and not idempotent; it is not
	 * destructive, and it reaches nothing outside the application.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool draftTask() {
		Map<String, Object> decision = object(map(AgentToolNames.CODE_KEY, string(), AgentToolNames.MESSAGE_KEY, string(),
													AgentToolNames.CALLS_KEY, array(JsonSchemas.integer())),
												AgentToolNames.CODE_KEY, AgentToolNames.MESSAGE_KEY, AgentToolNames.CALLS_KEY);
		Map<String, Object> unresolved = object(map(DefaultTaskRunner.STEP_KEY, string(), AgentToolNames.REASON_KEY, string(),
													AgentToolNames.CALLS_KEY, array(JsonSchemas.integer())),
												DefaultTaskRunner.STEP_KEY, AgentToolNames.REASON_KEY, AgentToolNames.CALLS_KEY);
		return new AgentTool(AgentToolNames.DRAFT_TASK,
								"Draft a task from this session",
								"Drafts a task from what you did in this session: the calls of the conversation c (or of " +
									"your latest) and of those it opened, with the queries and task runs just before " +
									"and among them. Each value you typed is an input, each record you chose is found " +
									"by its text, and same-shaped rows you added are a forEach over a collection " +
									"input; no bizId and no personal value is written into it. Answers the task's XML, " +
									"the decisions left to you and your user (each with the calls it rests on, by their " +
									"place in your session), and the steps it could not carry, each written in the XML " +
									"as an unresolved element that must be replaced before the task can be saved. A " +
									"draft confirmed preview is replayed in preview with your session's values, " +
									"saving nothing, and the replay decision says whether it would save what you did. " +
									"Nothing is kept once your calls have been idle as long as a conversation may be.",
								freeze(object(map(AgentToolNames.CONVERSATION_KEY, string()))),
								freeze(object(map(AgentToolNames.XML_KEY, string(), AgentToolNames.DECISIONS_KEY, array(decision),
													AgentToolNames.UNRESOLVED_KEY, array(unresolved)),
												AgentToolNames.XML_KEY, AgentToolNames.DECISIONS_KEY, AgentToolNames.UNRESOLVED_KEY)),
								AgentScope.write,
								ADDITIVE);
	}

	/**
	 * Returns the schema of what a task run answers: its id and status; when done, its outputs and the records it
	 * saved; when previewed, its pending changes, the step it stopped before and the c of its record.
	 *
	 * @param statuses the statuses the tool can answer; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> ran(@Nonnull List<String> statuses) {
		Map<String, Object> properties = runProperties();
		properties.put(AgentToolNames.STATUS_KEY, enumeration(statuses));
		return object(properties, AgentToolNames.RUN_KEY, AgentToolNames.STATUS_KEY);
	}

	/**
	 * Returns the properties of what a task run answers ({@link #ran}), with a status of any value.
	 *
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> runProperties() {
		Map<String, Object> saved = object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string()),
											AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, Bean.DOCUMENT_ID);
		Map<String, Object> pending = object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(),
													AgentToolNames.TITLE_KEY, string(), AgentToolNames.CHANGES_KEY, array(change()),
													AgentToolNames.HIDDEN_CHANGES_KEY, JsonSchemas.integer()),
												AgentToolNames.CONVERSATION_KEY, AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.CHANGES_KEY,
												AgentToolNames.HIDDEN_CHANGES_KEY);
		Map<String, Object> stoppedBefore = object(map(DefaultTaskRunner.STEP_KEY, string(), DefaultTaskRunner.STATEMENT_KEY, string()),
													DefaultTaskRunner.STEP_KEY, DefaultTaskRunner.STATEMENT_KEY);
		return map(AgentToolNames.RUN_KEY, string(), AgentToolNames.STATUS_KEY, string(), AgentToolNames.OUTPUTS_KEY, map(TYPE, TYPE_OBJECT),
					AgentToolNames.SAVED_KEY, array(saved), AgentToolNames.PENDING_KEY, array(pending), AgentToolNames.STOPPED_BEFORE_KEY, stoppedBefore,
					AgentToolNames.CONVERSATION_KEY, string());
	}

	/**
	 * Returns the schema of a changed bean, as {@value AgentToolNames#OBSERVE} with {@value AgentToolNames#CHANGES_KEY}
	 * lists it.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> change() {
		Map<String, Object> value = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.FROM_KEY, value(), AgentToolNames.TO_KEY, value()),
											AgentToolNames.BINDING_KEY, AgentToolNames.FROM_KEY, AgentToolNames.TO_KEY);
		Map<String, Object> row = object(map(AgentToolNames.BINDING_KEY, string(), Bean.DOCUMENT_ID, string()), AgentToolNames.BINDING_KEY, Bean.DOCUMENT_ID);
		return object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string(), AgentToolNames.CREATED_KEY, bool(),
							AgentToolNames.VALUES_KEY, array(value), AgentToolNames.ADDED_KEY, array(row), AgentToolNames.REMOVED_KEY, array(row)),
						AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, Bean.DOCUMENT_ID, AgentToolNames.CREATED_KEY, AgentToolNames.VALUES_KEY,
						AgentToolNames.ADDED_KEY, AgentToolNames.REMOVED_KEY);
	}

	/**
	 * Returns the names of an enum's constants, in order.
	 *
	 * @param values the constants; never {@code null}
	 * @return the names; never {@code null}
	 */
	private static @Nonnull List<String> names(@Nonnull Enum<?>[] values) {
		List<String> result = new ArrayList<>(values.length);
		for (Enum<?> value : values) {
			result.add(value.name());
		}
		return result;
	}

	/**
	 * Returns the schema of a list's filter, as {@value AgentToolNames#QUERY} and {@value AgentToolNames#ROWS} take it: terms that must all match,
	 * each a binding, an operator (whose description says what {@code notEquals} lists) and a value.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> filters() {
		Map<String, Object> filterValue = map(TYPE, List.of(TYPE_STRING, TYPE_NUMBER, TYPE_BOOLEAN, TYPE_NULL, TYPE_ARRAY),
												ITEMS, map(TYPE, List.of(TYPE_STRING, TYPE_NUMBER, TYPE_BOOLEAN)),
												MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_IN_VALUES));
		Map<String, Object> op = enumeration(FilterOp.codes());
		op.put(DESCRIPTION, NOT_EQUALS_NOTE);
		Map<String, Object> filter = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.OP_KEY, op,
												AgentToolNames.VALUE_KEY, filterValue),
											AgentToolNames.BINDING_KEY, AgentToolNames.OP_KEY);
		Map<String, Object> result = array(filter);
		result.put(MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_FILTER_TERMS));
		return result;
	}

	/**
	 * Returns the schema of a list's sort, as {@value AgentToolNames#QUERY} and {@value AgentToolNames#ROWS} take it: terms in order, each a
	 * binding and a direction.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> sorts() {
		List<String> directions = new ArrayList<>(2);
		for (SortDirection direction : SortDirection.values()) {
			directions.add(direction.name());
		}
		Map<String, Object> sort = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.DIRECTION_KEY, enumeration(directions)),
											AgentToolNames.BINDING_KEY);
		Map<String, Object> result = array(sort);
		result.put(MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_SORT_TERMS));
		return result;
	}

	/**
	 * Returns the read tools followed by the nineteen conversation tools, each needing {@link AgentScope#write}.
	 *
	 * @param readTools the read tools, in order; never {@code null}
	 * @return the tools, in the order they are listed; never {@code null}
	 */
	private static @Nonnull List<AgentTool> conversationTools(@Nonnull List<AgentTool> readTools) {
		Map<String, Object> observation = observation(false);
		Map<String, Object> c = map(AgentToolNames.CONVERSATION_KEY, string());
		Map<String, Object> members = array(string());
		members.put(MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_MEMBERS));
		Map<String, Object> pair = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.VALUE_KEY, value(), AgentToolNames.MEMBERS_KEY, members, AgentToolNames.GRID_KEY, string(),
												AgentToolNames.ROW_KEY, string()),
											AgentToolNames.BINDING_KEY);
		Map<String, Object> pairs = array(pair);
		pairs.put(MAX_ITEMS, Integer.valueOf(AgentToolNames.MAX_SET_VALUES));
		Map<String, Object> text = string();
		text.put(MIN_LENGTH, Integer.valueOf(AgentToolNames.MIN_SEARCH_TEXT));
		text.put(MAX_LENGTH, Integer.valueOf(AgentToolNames.MAX_SEARCH_TEXT));
		Map<String, Object> findColumn = object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.TYPE_KEY, string()), AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY);
		Map<String, Object> findRow = object(map(Bean.DOCUMENT_ID, string(), AgentToolNames.DESCRIPTION_KEY, string(), AgentToolNames.VALUES_KEY, map(TYPE, TYPE_OBJECT)),
												Bean.DOCUMENT_ID, AgentToolNames.VALUES_KEY);
		Map<String, Object> found = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.COLUMNS_KEY, array(findColumn), AgentToolNames.ROWS_KEY, array(findRow),
												AgentToolNames.START_KEY, JsonSchemas.integer(), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(), AgentToolNames.TOTAL_ROWS_KEY, JsonSchemas.integer(), AgentToolNames.MORE_KEY, bool()),
											AgentToolNames.BINDING_KEY, AgentToolNames.COLUMNS_KEY, AgentToolNames.ROWS_KEY, AgentToolNames.START_KEY, AgentToolNames.LIMIT_KEY, AgentToolNames.TOTAL_ROWS_KEY, AgentToolNames.MORE_KEY);
		List<AgentTool> result = new ArrayList<>(readTools);
		result.add(write(AgentToolNames.OPEN,
							"Open a record",
							"Opens a new record of a document, or an existing one by its bizId, in the view the user " +
								"would see, and answers its observation; its c starts the conversation.",
							object(map(AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string()), AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY),
							observation,
							ADDITIVE));
		result.add(write(AgentToolNames.OBSERVE,
							"Observe a record",
							"Answers what the view shows now: its visible fields with their labels, help, groups, " +
								"values and options, its visible tabs (disabled: true on one the user cannot select), " +
								"its actions (disabled: true on one shown that cannot run now), and the messages of the " +
								"last call. With changes: true, also what saving would commit: each new or changed " +
								"record with its changed values (from and to) and the rows its grids gained or lost, as " +
								"far as the views show them; hiddenChanges counts the rest.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.CHANGES_KEY, bool()), AgentToolNames.CONVERSATION_KEY),
							observation,
							READ_ONLY));
		result.add(write(AgentToolNames.SET,
							"Set fields",
							"Sets one field (binding and value) or several in order (values), each as the user would " +
								"type it and leave the field, running the view's handlers; all or nothing. Clear with " +
								"null; set a lookup to the bizId of a row that find answers; set a membership with members, " +
								"the bizIds of its members, from its options. For a cell of an inline " +
								"grid, give the grid's binding as grid, the row's bizId as row, and the column's binding.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.VALUE_KEY, value(), AgentToolNames.MEMBERS_KEY, members,
											AgentToolNames.GRID_KEY, string(), AgentToolNames.ROW_KEY, string(), AgentToolNames.VALUES_KEY, pairs),
									AgentToolNames.CONVERSATION_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.GET,
							"Get a field",
							"Answers the observation with the typed value of one field the view shows, enabled or not.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string()), AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							observation(true),
							READ_ONLY));
		result.add(write(AgentToolNames.ACTION,
							"Run an action",
							"Runs one of the custom actions the observation lists, by its name; custom actions only: " +
								"the save and delete tools run Save and Delete. One with confirm text needs confirmed: true; " +
								"one listed disabled is refused disabled.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.NAME_KEY, string(), AgentToolNames.CONFIRMED_KEY, bool()), AgentToolNames.CONVERSATION_KEY, AgentToolNames.NAME_KEY),
							observation,
							OPEN_WORLD));
		result.add(write(AgentToolNames.FIND,
							"Find lookup records",
							"Answers a page of the records a lookup field offers, as its drop-down lists them, " +
								"optionally those containing some text; set the lookup to a row's bizId. Changes nothing.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.TEXT_KEY, text,
										AgentToolNames.START_KEY, JsonSchemas.integer(0, Integer.MAX_VALUE), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(1, AgentToolNames.MAX_FIND_LIMIT)),
									AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							found,
							READ_ONLY));
		result.add(write(AgentToolNames.SAVE,
							"Save the record",
							"Saves the record as the view's Save does, with its validation, and answers the saved " +
								"record's observation; a Save with confirm text needs confirmed: true. Not while zoomed " +
								"in below the record (zoomedIn): zoom out first.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.CONFIRMED_KEY, bool()), AgentToolNames.CONVERSATION_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.CANCEL,
							"End the conversation",
							"Ends the conversation, discarding what was not saved. In a list grid's record opened in " +
								"this conversation, closes that record unsaved, goes back to the record below and " +
								"answers c, as the conversation goes on there. Always runs, whatever the view's Cancel " +
								"shows.",
							object(c, AgentToolNames.CONVERSATION_KEY),
							object(map(AgentToolNames.CANCELLED_KEY, bool(), AgentToolNames.CONVERSATION_KEY, string()), AgentToolNames.CANCELLED_KEY),
							DESTRUCTIVE));
		result.add(write(AgentToolNames.DELETE,
							"Delete the record",
							"Deletes the record as the view's Delete does, which ends the conversation; it needs " +
								"confirmed: true, and then the person's own confirmation. Not while zoomed in below the " +
								"record (zoomedIn). In a list grid's record opened in this conversation, it goes back to " +
								"the record below and answers c, as the conversation goes on there.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.CONFIRMED_KEY, bool()), AgentToolNames.CONVERSATION_KEY),
							object(map(AgentToolNames.DELETED_KEY, bool(), AgentToolNames.CONVERSATION_KEY, string()), AgentToolNames.DELETED_KEY),
							DESTRUCTIVE));
		rowTools(result, observation);
		contentTools(result, observation);
		return List.copyOf(result);
	}

	/**
	 * Adds the seven tools of grids and zoom: {@value AgentToolNames#ZOOM_IN}, {@value AgentToolNames#ZOOM_OUT}, {@value AgentToolNames#ADD}, {@value AgentToolNames#REMOVE},
	 * {@value AgentToolNames#SELECT}, {@value AgentToolNames#ROWS} and {@value AgentToolNames#OK}.
	 *
	 * @param result the tools so far, to add to; never {@code null}
	 * @param observation the schema of an observation; never {@code null}
	 */
	private static void rowTools(@Nonnull List<AgentTool> result, @Nonnull Map<String, Object> observation) {
		result.add(write(AgentToolNames.ZOOM_IN,
							"Zoom in",
							"Zooms into a row of a grid (binding and row, the row's bizId), or into an association " +
								"(the binding of a zoomIn widget, or of a lookup to edit its record), and answers its " +
								"view's observation; observe, set, get, find and action then work there until zoomOut. A " +
								"list grid's row opens in a new conversation, whose observation names this one in " +
								"openedFrom, unless the grid continues this conversation, which needs the record's " +
								"changes saved first (disabled). Refused notForAgents where leaving the zoom would run " +
								"an action whose policy is never.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.ROW_KEY, string()), AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							observation,
							ADDITIVE));
		result.add(write(AgentToolNames.ZOOM_OUT,
							"Zoom out",
							"Leaves the zoomed-in row or record as the view's ZoomOut does: checks it (refused invalid " +
								"with its messages, still zoomed in), keeps it in the record below, runs that view's " +
								"handlers, and answers its observation. Refused notZoomedIn at the record itself, and " +
								"disabled when the observation lists ZoomOut disabled.",
							object(map(AgentToolNames.CONVERSATION_KEY, string()), AgentToolNames.CONVERSATION_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.ADD,
							"Add a row",
							"Adds a new row to a grid (by its binding, or a list grid's name) and zooms into it, unless " +
								"the grid is inline; or a new record for a lookup (by its binding), attached to it and " +
								"zoomed into. A list grid's new record opens as zoomIn says, also needing the record's " +
								"changes saved first when it continues this conversation. A data grid's added " +
								"handlers are not run, as neither browser runs them. Refused notForAgents where " +
								"leaving the zoom would run an action whose policy is never.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string()), AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							observation,
							ADDITIVE));
		result.add(write(AgentToolNames.REMOVE,
							"Remove a row",
							"Removes a row of a grid (binding and row), or, with neither, the data grid row " +
								"zoomed into when its observation lists Remove, which zooms out; runs the bizlet's " +
								"Remove and the grid's removed handlers. An association is cleared by setting its " +
								"field to null, not removed. Nothing is deleted from the database until the " +
								"record is saved.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.ROW_KEY, string()), AgentToolNames.CONVERSATION_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.SELECT,
							"Select a row",
							"Selects a row of a grid (binding, or a list grid's name, and row), as clicking it does: " +
								"runs the grid's selected handlers. Without row, clears the grid's selection as its " +
								"Deselect does: runs its selected handlers, except that a grid that keeps the selected " +
								"row's id and has none selected runs nothing.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.ROW_KEY, string()),
									AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.ROWS,
							"Read a grid's rows",
							"Answers the observation with a page of a grid's rows (binding, or a list grid's name), " +
								"from offset, at most " + AgentToolNames.MAX_ROWS_LIMIT + "; a list grid's rows may be filtered and " +
								"sorted on its filterable and sortable columns as query takes them, unless its list " +
								"cannot be filtered (badRequest); " + NOT_EQUALS_NOTE + " A list grid over a query pages in a " +
								"stable order (bizId breaks ties); one over a model pages in the model's own order, " +
								"which may not be stable. Changes nothing.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.FILTER_KEY, filters(), AgentToolNames.SORT_KEY, sorts(),
											AgentToolNames.OFFSET_KEY, JsonSchemas.integer(0, Integer.MAX_VALUE), AgentToolNames.LIMIT_KEY, JsonSchemas.integer(1, AgentToolNames.MAX_ROWS_LIMIT)),
									AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							observation,
							READ_ONLY));
		result.add(write(AgentToolNames.OK,
							"Save and close",
							"Saves the record as the view's OK does, with its validation, and ends the conversation; " +
								"answers saved and the record's bizId. One with confirm text needs confirmed: true. Not " +
								"while zoomed in below the record (zoomedIn). In a list grid's record opened in this " +
								"conversation, it goes back to the record below and answers c, as the conversation goes on " +
								"there.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.CONFIRMED_KEY, bool()), AgentToolNames.CONVERSATION_KEY),
							object(map(AgentToolNames.SAVED_KEY, bool(), Bean.DOCUMENT_ID, string(), AgentToolNames.CONVERSATION_KEY, string()), AgentToolNames.SAVED_KEY, Bean.DOCUMENT_ID),
							DESTRUCTIVE));
		result.add(write(AgentToolNames.ANSWER,
							"Answer a question",
							"Answers the question a call asked (refused questionPending, its pendingQuestion shown by " +
								"observe too) with the code of one of its buttons, which runs that call again as it was " +
								"made (what it did outside its transaction before it asked runs again too), and " +
								"answers what it answers; a call that asks again is refused questionPending " +
								"with its next question. Ask your user which button they choose, and do not guess: the " +
								"question is theirs. A button in aborts ends the call with nothing run, and answers " +
								"the observation. A task run's question (runTask or endTask refused questionPending) is " +
								"answered with its id and the code of one of its options, and no c: the run goes on, " +
								"and the answer is what runTask answers. An answer for another or an expired question " +
								"is refused confirmationExpired.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.ID_KEY, string(), AgentToolNames.CODE_KEY, string()),
									AgentToolNames.ID_KEY, AgentToolNames.CODE_KEY),
							answered(observation),
							OPEN_WORLD));
	}

	/**
	 * Returns the schema of what {@value AgentToolNames#ANSWER} answers: what the call it runs again answers, an observation, or
	 * {@value AgentToolNames#OK}'s or {@value AgentToolNames#DELETE}'s result; or, for a task run's question, what the run
	 * answers ({@link #ran}); so any of their fields, none required.
	 *
	 * @param observation the observation's schema; never {@code null}
	 * @return the schema; never {@code null}
	 */
	@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
	private static @Nonnull Map<String, Object> answered(@Nonnull Map<String, Object> observation) {
		Map<String, Object> properties = new LinkedHashMap<>((Map<String, Object>) observation.get(PROPERTIES));
		properties.put(AgentToolNames.DELETED_KEY, bool());
		Map<String, Object> run = runProperties();
		// a task run's saved records, or an ok's saved: the run's array schema, its type widened to a boolean too
		Map<String, Object> saved = new LinkedHashMap<>((Map<String, Object>) run.get(AgentToolNames.SAVED_KEY));
		saved.put(TYPE, List.of(TYPE_BOOLEAN, TYPE_ARRAY));
		run.put(AgentToolNames.SAVED_KEY, saved);
		properties.putAll(run);
		return object(properties);
	}

	/**
	 * Adds the two tools of content fields: {@value AgentToolNames#ATTACH} and {@value AgentToolNames#DOWNLOAD}. The base64 an {@value AgentToolNames#ATTACH}
	 * takes is at most that of a file at the content upload limit, as the tools are first built, so that a client can
	 * refuse a larger file before sending it.
	 *
	 * @param result the tools so far, to add to; never {@code null}
	 * @param observation the schema of an observation; never {@code null}
	 */
	private static void contentTools(@Nonnull List<AgentTool> result, @Nonnull Map<String, Object> observation) {
		// the base64 of a file at the content upload limit, the most a write token's body carries
		Map<String, Object> base64 = string();
		base64.put(MAX_LENGTH, Integer.valueOf((int) Math.min(AgentContent.maximumAttachBase64Length(), Integer.MAX_VALUE)));
		result.add(write(AgentToolNames.ATTACH,
							"Attach a file",
							"Stores a file (fileName, contentType, and its bytes as base64) and sets a content or " +
								"image field to it, as the user would upload it in a browser: the same limits on its " +
								"size, name and kind (tooLarge for one too big), then the field's handlers run as for " +
								"set. The file is stored at once, outside the call: if the call is refused or held " +
								"after that, or repeated when the person confirms or answers it, the stored copy no " +
								"record points to is removed by Skyve later. Clear a field by setting it to null. Not " +
								"for a signature (notForAgents).",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentContent.FILE_NAME_KEY, string(),
											AgentContent.CONTENT_TYPE_KEY, string(), AgentToolNames.BASE64_KEY, base64),
									AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY, AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, AgentToolNames.BASE64_KEY),
							observation,
							DESTRUCTIVE));
		result.add(write(AgentToolNames.DOWNLOAD,
							"Download a file",
							"Answers the file of a content or image field the view shows: a PNG, JPEG, GIF or " +
								"WebP image as an image, a text, JSON, XML or CSV file in UTF-8 as an embedded resource " +
								"with its text, any other file as an embedded resource with its bytes; with its binding, " +
								"fileName, contentType and size. At most " + AgentContent.DOWNLOAD_MAXIMUM_BYTES +
								" bytes (tooLarge). Changes nothing.",
							object(map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.BINDING_KEY, string()), AgentToolNames.CONVERSATION_KEY, AgentToolNames.BINDING_KEY),
							object(map(AgentToolNames.BINDING_KEY, string(), AgentContent.FILE_NAME_KEY, string(), AgentContent.CONTENT_TYPE_KEY, string(),
											AgentContent.SIZE_KEY, JsonSchemas.integer()),
									AgentToolNames.BINDING_KEY, AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, AgentContent.SIZE_KEY),
							READ_ONLY));
	}

	/**
	 * Builds a tool that needs {@link AgentScope#write}: a conversation tool, or a task run's.
	 *
	 * @param name the tool's name; never {@code null}
	 * @param title the tool's title; never {@code null}
	 * @param description the tool's description; never {@code null}
	 * @param input the tool's input schema; never {@code null}
	 * @param output the tool's output schema; never {@code null}
	 * @param annotations the tool's MCP annotations; never {@code null}
	 * @return the tool, its schemas unmodifiable; never {@code null}
	 */
	private static @Nonnull AgentTool write(@Nonnull String name,
											@Nonnull String title,
											@Nonnull String description,
											@Nonnull Map<String, Object> input,
											@Nonnull Map<String, Object> output,
											@Nonnull AgentToolAnnotations annotations) {
		return new AgentTool(name, title, description, freeze(input), freeze(output), AgentScope.write, annotations);
	}

	/**
	 * Builds a surfaced task's tool ({@link SurfacedTasks}): its arguments are the task's inputs, and it answers what
	 * {@value AgentToolNames#RUN_TASK} answers, its {@value AgentToolNames#OUTPUTS_KEY} the task's own.
	 *
	 * @param name the tool's name, {@code <module>_<Name>}; never {@code null}
	 * @param title the task's title; never {@code null}
	 * @param description what the tool does; never {@code null}
	 * @param inputs the schema of the task's inputs; never {@code null}
	 * @param outputs the schema of the task's outputs; never {@code null}
	 * @param annotations the annotations of the task's effect; never {@code null}
	 * @return the tool, its schemas unmodifiable; never {@code null}
	 */
	static @Nonnull AgentTool surfaced(@Nonnull String name,
										@Nonnull String title,
										@Nonnull String description,
										@Nonnull Map<String, Object> inputs,
										@Nonnull Map<String, Object> outputs,
										@Nonnull AgentToolAnnotations annotations) {
		Map<String, Object> output = ran(List.of(AgentToolNames.DONE_STATUS, AgentToolNames.PREVIEWED_STATUS));
		@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
		Map<String, Object> properties = (Map<String, Object>) output.get(PROPERTIES);
		properties.put(AgentToolNames.OUTPUTS_KEY, outputs);
		return write(name, title, description, inputs, output, annotations);
	}

	/**
	 * Returns the schema of an observation, as the conversation tools answer it.
	 *
	 * @param value whether the observation holds a field's {@code value}, as {@value AgentToolNames#GET} answers it
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> observation(boolean value) {
		Map<String, Object> field = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.LABEL_KEY, string(), AgentToolNames.HELP_KEY, string(), AgentToolNames.GROUP_KEY, array(string()),
												AgentToolNames.TYPE_KEY, string(), AgentToolNames.VALUE_KEY, observedValue(), AgentToolNames.REQUIRED_KEY, bool(), AgentToolNames.DISABLED_KEY, bool(),
												AgentToolNames.OPTIONS_KEY, array(option()), AgentToolNames.OPTIONS_TRUNCATED_KEY, bool(), AgentToolNames.LOOKUP_KEY, string(),
												AgentToolNames.DESCRIPTION_KEY, string(), AgentToolNames.MEMBERS_KEY, array(string())),
											AgentToolNames.BINDING_KEY, AgentToolNames.LABEL_KEY, AgentToolNames.TYPE_KEY, AgentToolNames.REQUIRED_KEY, AgentToolNames.DISABLED_KEY);
		Map<String, Object> display = object(map(AgentToolNames.KIND_KEY, enumeration(DISPLAY_KINDS), AgentToolNames.BINDING_KEY, string(),
												AgentToolNames.TEXT_KEY, string(), AgentToolNames.GROUP_KEY, array(string())),
											AgentToolNames.KIND_KEY, AgentToolNames.TEXT_KEY);
		Map<String, Object> action = object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.LABEL_KEY, string(), AgentRefusal.CONFIRM_KEY, string(),
												AgentToolNames.POLICY_KEY, enumeration(List.of(AgentPolicy.human.name(), AgentPolicy.never.name())),
												AgentToolNames.DISABLED_KEY, bool()),
											AgentToolNames.NAME_KEY, AgentToolNames.LABEL_KEY);
		Map<String, Object> tab = object(map(AgentToolNames.TITLE_KEY, string(), AgentToolNames.GROUP_KEY, array(string()), AgentToolNames.DISABLED_KEY, bool()),
											AgentToolNames.TITLE_KEY);
		Map<String, Object> message = object(map(AgentToolNames.SEVERITY_KEY, string(), AgentToolNames.SUMMARY_KEY, string()), AgentToolNames.SEVERITY_KEY);
		Map<String, Object> frame = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.ROW_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(), AgentToolNames.TITLE_KEY, string()),
											AgentToolNames.BINDING_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.TITLE_KEY);
		Map<String, Object> override = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.DISABLED_KEY, bool(), AgentToolNames.INVISIBLE_KEY, bool()), AgentToolNames.BINDING_KEY);
		Map<String, Object> question = object(map(AgentToolNames.ID_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.MESSAGE_KEY, string(),
													AgentToolNames.BUTTONS_KEY, array(enumeration(BUTTON_CODES)), AgentToolNames.ABORTS_KEY, array(enumeration(BUTTON_CODES))),
												AgentToolNames.ID_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.MESSAGE_KEY, AgentToolNames.BUTTONS_KEY);
		Map<String, Object> properties = map(AgentToolNames.CONVERSATION_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.MODULE_KEY, string(),
												AgentToolNames.DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string(), AgentToolNames.CREATED_KEY, bool(),
												AgentToolNames.PERSISTED_KEY, bool(), AgentToolNames.ZOOM_KEY, array(frame), AgentToolNames.FIELDS_KEY, array(field),
												AgentToolNames.ACTIONS_KEY, array(action), AgentToolNames.MESSAGES_KEY, array(message), AgentToolNames.GRIDS_KEY, array(grid()),
												AgentToolNames.DISPLAY_KEY, array(display), AgentToolNames.TABS_KEY, array(tab), AgentToolNames.CLIENT_OVERRIDES_KEY, array(override),
												AgentToolNames.OPENED_FROM_KEY, string(),
												AgentRefusal.PENDING_QUESTION_KEY, question, AgentToolNames.CHANGES_KEY, array(change()),
												AgentToolNames.HIDDEN_CHANGES_KEY, JsonSchemas.integer());
		List<String> required = new ArrayList<>(List.of(AgentToolNames.CONVERSATION_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY, Bean.DOCUMENT_ID,
														AgentToolNames.CREATED_KEY, AgentToolNames.PERSISTED_KEY, AgentToolNames.FIELDS_KEY, AgentToolNames.ACTIONS_KEY, AgentToolNames.MESSAGES_KEY));
		if (value) {
			properties.put(AgentToolNames.VALUE_KEY, observedValue());
			required.add(AgentToolNames.VALUE_KEY);
		}
		return object(properties, required.toArray(new String[required.size()]));
	}

	/**
	 * Returns the schema of a grid of an observation: a data grid or repeater by its binding, or a list grid, list
	 * repeater or tree grid by its name with its query or model; its columns, its rows (each with its bizId, its typed
	 * values, and what it offers; a list grid's with its module and document, a tree grid's with its parent's bizId) and
	 * what it offers. A data grid's column of a combo or radio with a constant or variant domain lists its options, as a
	 * field does.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> grid() {
		Map<String, Object> column = object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.LABEL_KEY, string(), AgentToolNames.TYPE_KEY, string(), AgentToolNames.EDITABLE_KEY, bool(),
													AgentToolNames.SORTABLE_KEY, bool(), AgentToolNames.FILTERABLE_KEY, bool(), AgentToolNames.OPTIONS_KEY, array(option()),
													AgentToolNames.OPTIONS_TRUNCATED_KEY, bool()),
												AgentToolNames.BINDING_KEY, AgentToolNames.LABEL_KEY, AgentToolNames.EDITABLE_KEY);
		Map<String, Object> row = object(map(Bean.DOCUMENT_ID, string(), AgentToolNames.MODULE_KEY, string(), AgentToolNames.DOCUMENT_KEY, string(),
												AgentToolNames.PARENT_ID_KEY, string(), AgentToolNames.VALUES_KEY, map(TYPE, TYPE_OBJECT),
												AgentToolNames.CAN_ZOOM_KEY, bool(), AgentToolNames.CAN_REMOVE_KEY, bool()),
											Bean.DOCUMENT_ID, AgentToolNames.VALUES_KEY, AgentToolNames.CAN_ZOOM_KEY, AgentToolNames.CAN_REMOVE_KEY);
		List<String> kinds = List.of(AgentToolNames.DATA_GRID_KIND, AgentToolNames.DATA_REPEATER_KIND, AgentToolNames.LIST_GRID_KIND, AgentToolNames.LIST_REPEATER_KIND, AgentToolNames.TREE_GRID_KIND);
		return object(map(AgentToolNames.BINDING_KEY, string(), AgentToolNames.NAME_KEY, string(), AgentToolNames.KIND_KEY, enumeration(kinds), AgentToolNames.LABEL_KEY, string(),
							AgentToolNames.QUERY_KEY, string(), AgentToolNames.MODEL_KEY, string(), AgentToolNames.INLINE_KEY, bool(), AgentToolNames.CAN_ADD_KEY, bool(),
							AgentToolNames.CAN_SELECT_KEY, bool(), AgentToolNames.COLUMNS_KEY, array(column), AgentToolNames.ROWS_KEY, array(row), AgentToolNames.OFFSET_KEY, JsonSchemas.integer(),
							AgentToolNames.TOTAL_KEY, JsonSchemas.integer(), AgentToolNames.TRUNCATED_KEY, bool()),
						AgentToolNames.KIND_KEY, AgentToolNames.INLINE_KEY, AgentToolNames.CAN_ADD_KEY, AgentToolNames.CAN_SELECT_KEY, AgentToolNames.COLUMNS_KEY, AgentToolNames.ROWS_KEY, AgentToolNames.TOTAL_KEY, AgentToolNames.TRUNCATED_KEY);
	}

	/**
	 * Returns the schema of an option of a field or a data grid's column: a domain value's code and description.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> option() {
		return object(map(AgentToolNames.CODE_KEY, string(), AgentToolNames.DESCRIPTION_KEY, string()), AgentToolNames.CODE_KEY, AgentToolNames.DESCRIPTION_KEY);
	}

	/**
	 * Returns the schema of a list's column, as {@value AgentToolNames#DESCRIBE_DOCUMENT} and {@value AgentToolNames#QUERY} answer it.
	 *
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> column() {
		return object(map(AgentToolNames.NAME_KEY, string(), AgentToolNames.BINDING_KEY, string(), AgentToolNames.TITLE_KEY, string(), AgentToolNames.TYPE_KEY, string(),
							AgentToolNames.HIDDEN_KEY, bool(), AgentToolNames.SORTABLE_KEY, bool(), AgentToolNames.FILTERABLE_KEY, bool()),
						AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY, AgentToolNames.SORTABLE_KEY, AgentToolNames.FILTERABLE_KEY);
	}

	/**
	 * Returns an unmodifiable copy of a schema, all the way down, so that no caller of {@link #tools(AgentPrincipal)}
	 * can change a schema that every request shares.
	 *
	 * @param schema the schema; never {@code null}
	 * @return the copy, in the same order; never {@code null}
	 */
	@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
	private static @Nonnull Map<String, Object> freeze(@Nonnull Map<String, Object> schema) {
		return (Map<String, Object>) frozen(schema);
	}

	/**
	 * Returns an unmodifiable copy of a schema value: a map or list copied all the way down, or the scalar itself.
	 *
	 * @param value the value; never {@code null}
	 * @return the copy, or the value if it is a scalar; never {@code null}
	 */
	private static @Nonnull Object frozen(@Nonnull Object value) {
		if (value instanceof Map<?, ?> map) {
			Map<Object, Object> result = new LinkedHashMap<>(map.size() * 4 / 3 + 1);
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				result.put(entry.getKey(), frozen(entry.getValue()));
			}
			return Collections.unmodifiableMap(result);
		}
		if (value instanceof List<?> list) {
			List<Object> result = new ArrayList<>(list.size());
			for (Object item : list) {
				result.add(frozen(item));
			}
			return Collections.unmodifiableList(result);
		}
		return value;
	}

	/**
	 * Returns the schema of a binding's value as {@link AgentValues} writes and reads it: a string, number, boolean or
	 * {@code null}.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> value() {
		return map(TYPE, List.of(TYPE_STRING, TYPE_NUMBER, TYPE_BOOLEAN, TYPE_NULL));
	}

	/**
	 * Returns the schema of a field's value as the observation and {@value AgentToolNames#GET} give it: a value as {@link #value()}
	 * gives it, or for a content or image field, an object of its file's {@code fileName}, {@code contentType} and
	 * {@code size}.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> observedValue() {
		return map(TYPE, List.of(TYPE_STRING, TYPE_NUMBER, TYPE_BOOLEAN, TYPE_OBJECT, TYPE_NULL));
	}
}
