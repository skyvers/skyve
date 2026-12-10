package org.skyve.impl.web.service.agent;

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
import org.skyve.dialog.Question.Button;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.view.ViewGuard.Display;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.controller.AgentPolicy;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent service's tool registry: the four read tools and the nineteen conversation tools with their JSON Schemas, the
 * instructions a transport gives an agent, and the reading of a call's arguments, which refuses anything a tool's
 * input schema does not allow.
 *
 * <p>Threading: thread-safe; the tools are built once, and their schemas are unmodifiable all the way down.
 */
final class AgentTools {
	/** The tool that maps what the user can reach. */
	static final String DESCRIBE_SYSTEM = "describeSystem";
	/** The tool that describes one document. */
	static final String DESCRIBE_DOCUMENT = "describeDocument";
	/** The tool that searches the names, titles and descriptions of what the user can see. */
	static final String SEARCH_METADATA = "searchMetadata";
	/** The tool that reads rows of a list. */
	static final String QUERY = "query";
	/** The conversation tool that opens a new or existing record in its view. */
	static final String OPEN = "open";
	/** The conversation tool that observes the record in its view. */
	static final String OBSERVE = "observe";
	/** The conversation tool that sets one or more fields. */
	static final String SET = "set";
	/** The conversation tool that reads one field. */
	static final String GET = "get";
	/** The conversation tool that runs one of the view's actions. */
	static final String ACTION = "action";
	/** The conversation tool that finds the records a lookup offers. */
	static final String FIND = "find";
	/** The conversation tool that saves the record. */
	static final String SAVE = "save";
	/** The conversation tool that ends the conversation, discarding what was not saved. */
	static final String CANCEL = "cancel";
	/** The conversation tool that deletes the record. */
	static final String DELETE = "delete";
	/** The conversation tool that zooms into a grid's row or an association. */
	static final String ZOOM_IN = "zoomIn";
	/** The conversation tool that zooms out of the current frame, back to the one it was zoomed into from. */
	static final String ZOOM_OUT = "zoomOut";
	/** The conversation tool that adds a row to a grid, or a new record to a lookup. */
	static final String ADD = "add";
	/** The conversation tool that removes a grid's row, or the data grid row zoomed into. */
	static final String REMOVE = "remove";
	/** The conversation tool that selects a grid's row. */
	static final String SELECT = "select";
	/** The conversation tool that reads more rows of a grid than the observation shows. */
	static final String ROWS = "rows";
	/** The conversation tool that saves the record as the view's OK does, and ends the conversation. */
	static final String OK = "ok";
	/** The conversation tool that stores a file and sets a content field to it. */
	static final String ATTACH = "attach";
	/** The conversation tool that answers a content field's file. */
	static final String DOWNLOAD = "download";
	/** The conversation tool that answers the question a call asked, and runs that call again. */
	static final String ANSWER = "answer";

	// the names of arguments and of the fields of results, which the tools share
	/** The argument or result field {@value}. */
	static final String MODULE_KEY = "module";
	/** The argument or result field {@value}. */
	static final String DOCUMENT_KEY = "document";
	/** The argument or result field {@value}. */
	static final String QUERY_KEY = "query";
	/** The argument or result field {@value}. */
	static final String TITLE_KEY = "title";
	/** The argument or result field {@value}. */
	static final String DESCRIPTION_KEY = "description";
	/** The argument or result field {@value}. */
	static final String BINDING_KEY = "binding";
	/** The argument or result field {@value}. */
	static final String START_KEY = "start";
	/** The argument or result field {@value}. */
	static final String LIMIT_KEY = "limit";
	/** The argument or result field {@value}. */
	static final String FILTER_KEY = "filter";
	/** The argument or result field {@value}. */
	static final String SORT_KEY = "sort";
	/** The argument or result field {@value}. */
	static final String VALUES_KEY = "values";
	/** The argument or result field {@value}. */
	static final String COLUMNS_KEY = "columns";
	/** The argument or result field {@value}. */
	static final String REQUIRED_KEY = "required";
	/** The argument or result field {@value}. */
	static final String SINGULAR_ALIAS_KEY = "singularAlias";
	/** The argument or result field {@value}. */
	static final String PLURAL_ALIAS_KEY = "pluralAlias";
	/** The argument or result field {@value}. */
	static final String NAME_KEY = "name";
	/** The field {@value} of an observation's field or action: what the view labels it. */
	static final String LABEL_KEY = "label";
	/** The argument or result field {@value}. */
	static final String ROWS_KEY = "rows";
	/** The argument or result field {@value}. */
	static final String KIND_KEY = "kind";
	/** The result field {@value}, which says why a list cannot be queried. */
	static final String UNSUPPORTED_KEY = "unsupported";
	/** The result field {@value}. */
	static final String APPLICATION_KEY = "application";
	/** The result field {@value}. */
	static final String CUSTOMER_KEY = "customer";
	/** The result field {@value}. */
	static final String USER_KEY = "user";
	/** The result field {@value}. */
	static final String CONTACT_NAME_KEY = "contactName";
	/** The result field {@value}. */
	static final String MODULES_KEY = "modules";
	/** The result field {@value}. */
	static final String INSTRUCTIONS_KEY = "instructions";
	/** The result field {@value}. */
	static final String LISTS_KEY = "lists";
	/** The result field {@value}, the titles of the menu groups a list or an edit item is in. */
	static final String PATH_KEY = "path";
	/** The result field {@value}, a module's menu items that open a document. */
	static final String EDITS_KEY = "edits";
	/** The result field {@value}. */
	static final String DOCUMENTS_KEY = "documents";
	/** The result field {@value}. */
	static final String ATTRIBUTES_KEY = "attributes";
	/** The result field {@value}. */
	static final String QUERIES_KEY = "queries";
	/** The result field {@value}, an attribute's display name. */
	static final String DISPLAY_NAME_KEY = "displayName";
	/** The result field {@value}, a Skyve attribute type. */
	static final String TYPE_KEY = "type";
	/** The result field {@value}. */
	static final String LENGTH_KEY = "length";
	/** The result field {@value}. */
	static final String SCALE_KEY = "scale";
	/** The result field {@value}, an enumeration value's code; and the argument of {@value #ANSWER}, a button's code. */
	static final String CODE_KEY = "code";
	/** The result field {@value}. */
	static final String HIDDEN_KEY = "hidden";
	/** The result field {@value}. */
	static final String SORTABLE_KEY = "sortable";
	/** The result field {@value}. */
	static final String FILTERABLE_KEY = "filterable";
	/** The result field {@value}. */
	static final String TOTAL_ROWS_KEY = "totalRows";
	/** The result field {@value}, whether there are rows after the page. */
	static final String MORE_KEY = "more";
	/** The result field {@value}. */
	static final String HITS_KEY = "hits";
	/** The argument {@value} of {@value #SEARCH_METADATA}. */
	static final String TEXT_KEY = "text";
	/** The kind of a search hit that is an attribute, beside {@value #MODULE_KEY}, {@value #DOCUMENT_KEY} and {@value #QUERY_KEY}. */
	static final String ATTRIBUTE_KIND = "attribute";
	/** The field {@value} of a filter term. */
	static final String OP_KEY = "op";
	/** The field {@value} of a filter term. */
	static final String VALUE_KEY = "value";
	/** The field {@value} of a sort term. */
	static final String DIRECTION_KEY = "direction";
	/** The argument or result field {@value}: a conversation's web id. */
	static final String CONVERSATION_KEY = "c";
	/** The argument {@value} of {@value #ACTION} and {@value #DELETE}. */
	static final String CONFIRMED_KEY = "confirmed";
	/** The result field {@value} of {@value #DELETE}. */
	static final String DELETED_KEY = "deleted";
	/** The result field {@value} of {@value #CANCEL}. */
	static final String CANCELLED_KEY = "cancelled";
	/** The observation field {@value}: whether the bean is new in this conversation. */
	static final String CREATED_KEY = "created";
	/** The observation field {@value}: whether the bean is in the database. */
	static final String PERSISTED_KEY = "persisted";
	/** The observation field {@value}: the view's fields. */
	static final String FIELDS_KEY = "fields";
	/** The observation field {@value}: the actions the view offers. */
	static final String ACTIONS_KEY = "actions";
	/**
	 * The field {@value} of an observed action: its agent policy, {@code human} (the person is asked before it
	 * runs) or {@code never} (no agent may run it); absent when it is {@code allow}.
	 */
	static final String POLICY_KEY = "policy";
	/** The observation field {@value}: the messages and growls since the last observation. */
	static final String MESSAGES_KEY = "messages";
	/** The field {@value} of an observed field: its help text. */
	static final String HELP_KEY = "help";
	/** The field {@value} of an observed field: the titles of the borders and tabs it sits in. */
	static final String GROUP_KEY = "group";
	/** The field {@value} of an observed field or action: whether it is disabled. */
	static final String DISABLED_KEY = "disabled";
	/** The field {@value} of an observed field: the values a combo or radio group offers. */
	static final String OPTIONS_KEY = "options";
	/** The field {@value} of an observed field: whether there were more options than it lists. */
	static final String OPTIONS_TRUNCATED_KEY = "optionsTruncated";
	/** The field {@value} of an observed field: the query or model {@value #FIND} searches for it. */
	static final String LOOKUP_KEY = "lookup";
	/** The field {@value} of a message: its severity. */
	static final String SEVERITY_KEY = "severity";
	/** The field {@value} of a message: its text. */
	static final String SUMMARY_KEY = "summary";
	/** The argument or field {@value}: a grid row's bizId. */
	static final String ROW_KEY = "row";
	/** The argument {@value} of {@value #SET}: the grid an inline cell is in. */
	static final String GRID_KEY = "grid";
	/** The argument or grid field {@value} of {@value #ROWS}: the first row, from 0. */
	static final String OFFSET_KEY = "offset";
	/** The observation field {@value}: the path from the record to the current frame, outermost first. */
	static final String ZOOM_KEY = "zoom";
	/** The observation field {@value}: the grids of the current frame's view. */
	static final String GRIDS_KEY = "grids";
	/**
	 * The observation field {@value}: what SmartClient's client-only event actions ({@code setDisabled},
	 * {@code setInvisible}, {@code toggleDisabled}, {@code toggleVisibility}) changed on the view since its last server
	 * answer, by binding; absent when they changed nothing. The fields already show the result.
	 */
	static final String CLIENT_OVERRIDES_KEY = "clientOverrides";
	/**
	 * The observation field {@value}: the view's visible display widgets (blurbs, labels, links and progress bars), in
	 * view order, each with its kind, its binding when it shows a binding's value, its text and its group; read only.
	 */
	static final String DISPLAY_KEY = "display";
	/**
	 * The argument, or field of an observed membership ({@code listMembership} or {@code checkMembership}), {@value}:
	 * its members' bizIds, in order; the field's options are its candidates.
	 */
	static final String MEMBERS_KEY = "members";
	/** The field {@value} of a client override: whether its field is forced hidden ({@code true}) or shown. */
	static final String INVISIBLE_KEY = "invisible";
	/** The observation field {@value}: the conversation the agent opened this one from, by a list grid's zoom or add. */
	static final String OPENED_FROM_KEY = "openedFrom";
	/** The argument {@value} of {@value #ATTACH}: the file's bytes in base64. */
	static final String BASE64_KEY = "base64";
	/** The result field {@value} of {@value #OK}. */
	static final String SAVED_KEY = "saved";
	/** The field {@value} of a grid: a list grid's model. */
	static final String MODEL_KEY = "model";
	/** The field {@value} of a grid: whether its cells are edited in the grid. */
	static final String INLINE_KEY = "inline";
	/** The field {@value} of a grid: whether it offers add. */
	static final String CAN_ADD_KEY = "canAdd";
	/** The field {@value} of a grid: whether it offers select. */
	static final String CAN_SELECT_KEY = "canSelect";
	/** The field {@value} of a grid's row: whether it offers zoom. */
	static final String CAN_ZOOM_KEY = "canZoom";
	/** The field {@value} of a grid's row: whether it offers remove. */
	static final String CAN_REMOVE_KEY = "canRemove";
	/** The field {@value} of a grid's column: whether its cells can be set inline. */
	static final String EDITABLE_KEY = "editable";
	/** The field {@value} of a grid: how many rows it has. */
	static final String TOTAL_KEY = "total";
	/** The field {@value} of a grid: whether it has rows after those shown. */
	static final String TRUNCATED_KEY = "truncated";
	/** The field {@value} of a tree grid's row: its parent's bizId. */
	static final String PARENT_ID_KEY = "parentId";
	/** The kind of a grid that is a data grid. */
	static final String DATA_GRID_KIND = "dataGrid";
	/** The kind of a grid that is a data repeater, which offers nothing. */
	static final String DATA_REPEATER_KIND = "dataRepeater";
	/** The kind of a grid that is a list grid. */
	static final String LIST_GRID_KIND = "listGrid";
	/** The kind of a grid that is a list repeater, which offers nothing. */
	static final String LIST_REPEATER_KIND = "listRepeater";
	/** The kind of a grid that is a tree grid, a list grid whose rows have parents. */
	static final String TREE_GRID_KIND = "treeGrid";
	/** The argument of {@value #ANSWER}, and the result field {@value} of a pending question: the question's id. */
	static final String ID_KEY = "id";
	/** The result field {@value} of a pending question: what it asks, as plain text. */
	static final String MESSAGE_KEY = "message";
	/** The result field {@value} of a pending question: its buttons' codes, in order. */
	static final String BUTTONS_KEY = "buttons";
	/** The result field {@value} of a pending question: the codes of its buttons that end the call with nothing run. */
	static final String ABORTS_KEY = "aborts";

	/** The JSON Schema keyword that names a value's types. */
	private static final String SCHEMA_TYPE = "type";
	/** The JSON Schema keyword that bounds an array's length. */
	private static final String MAX_ITEMS = "maxItems";
	/** The JSON Schema type {@value}. */
	private static final String OBJECT_TYPE = "object";
	/** The JSON Schema type {@value}. */
	private static final String ARRAY_TYPE = "array";
	/** The JSON Schema type {@value}. */
	private static final String STRING_TYPE = "string";
	/** The JSON Schema type {@value}. */
	private static final String NUMBER_TYPE = "number";
	/** The JSON Schema type {@value}. */
	private static final String INTEGER_TYPE = "integer";
	/** The JSON Schema type {@value}. */
	private static final String BOOLEAN_TYPE = "boolean";
	/** The JSON Schema type {@value}. */
	private static final String NULL_TYPE = "null";

	/** The most rows a page of {@value #QUERY} answers. */
	static final int MAX_QUERY_LIMIT = 100;
	/** The rows a page of {@value #QUERY} answers when the call does not say. */
	static final int DEFAULT_QUERY_LIMIT = 25;
	/** The most values an {@code in} filter of {@value #QUERY} takes. */
	static final int MAX_IN_VALUES = 100;
	/**
	 * The most terms a filter of {@value #QUERY} takes: more than a list has filterable columns in practice, and at most
	 * 2,000 bind parameters with {@value #MAX_IN_VALUES}-value {@code in} terms, under SQL Server's 2,100.
	 */
	static final int MAX_FILTER_TERMS = 20;
	/**
	 * The most terms a sort of {@value #QUERY} takes: a further key seldom changes the order, and each adds an
	 * ordering, and perhaps a join, to the statement.
	 */
	static final int MAX_SORT_TERMS = 5;
	/** The most hits {@value #SEARCH_METADATA} answers. */
	static final int MAX_SEARCH_LIMIT = 50;
	/** The hits {@value #SEARCH_METADATA} answers when the call does not say. */
	static final int DEFAULT_SEARCH_LIMIT = 20;
	/** The shortest text {@value #SEARCH_METADATA} searches for. */
	static final int MIN_SEARCH_TEXT = 2;
	/** The longest text {@value #SEARCH_METADATA} searches for. */
	static final int MAX_SEARCH_TEXT = 100;
	/** The most bindings one {@value #SET} sets. */
	static final int MAX_SET_VALUES = 50;
	/** The kinds of display widget an observation lists, as the view's XML names them. */
	private static final List<String> DISPLAY_KINDS = Arrays.stream(Display.Kind.values()).map(Display.Kind::getName).toList();
	/** The codes of every button a question can have. */
	private static final List<String> BUTTON_CODES = Arrays.stream(Button.values()).map(Button::name).toList();
	/** The most members one membership is set to by one {@value #SET}. */
	static final int MAX_MEMBERS = 500;
	/** The most rows a page of {@value #FIND} answers. */
	static final int MAX_FIND_LIMIT = 50;
	/** The rows a page of {@value #FIND} answers when the call does not say. */
	static final int DEFAULT_FIND_LIMIT = 20;
	/** The most rows of each grid an observation shows. */
	static final int MAX_GRID_ROWS = 50;
	/** The most rows a page of {@value #ROWS} answers. */
	static final int MAX_ROWS_LIMIT = 200;
	/** The rows a page of {@value #ROWS} answers when the call does not say. */
	static final int DEFAULT_ROWS_LIMIT = MAX_GRID_ROWS;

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
										"answer and cancel work on the conversation.";

	/** The tools, in the order they are listed. */
	private static final List<AgentTool> TOOLS = conversationTools(List.of(describeSystem(), describeDocument(), searchMetadata(), query()));

	/**
	 * Prevents instances: the registry is static.
	 */
	private AgentTools() {
	}

	/**
	 * Returns the tools a principal may call, in a fixed order.
	 *
	 * <p>Complexity: O(t) time, where t is the number of tools.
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
		return result;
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
	 * Builds the {@value #DESCRIBE_SYSTEM} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool describeSystem() {
		Map<String, Object> list = object(map(QUERY_KEY, string(), DOCUMENT_KEY, string(), MODEL_KEY, string(), TITLE_KEY, string(),
												MODULE_KEY, string(), PATH_KEY, string()),
											TITLE_KEY, MODULE_KEY);
		Map<String, Object> edit = object(map(DOCUMENT_KEY, string(), TITLE_KEY, string(), MODULE_KEY, string(), PATH_KEY, string()),
											DOCUMENT_KEY, TITLE_KEY, MODULE_KEY);
		Map<String, Object> document = object(map(MODULE_KEY, string(), NAME_KEY, string(), SINGULAR_ALIAS_KEY, string(),
													PLURAL_ALIAS_KEY, string(), DESCRIPTION_KEY, string()),
												MODULE_KEY, NAME_KEY, SINGULAR_ALIAS_KEY, PLURAL_ALIAS_KEY);
		Map<String, Object> module = object(map(NAME_KEY, string(), TITLE_KEY, string(),
												LISTS_KEY, array(list), EDITS_KEY, array(edit), DOCUMENTS_KEY, array(document)),
											NAME_KEY, TITLE_KEY, LISTS_KEY, EDITS_KEY, DOCUMENTS_KEY);
		Map<String, Object> output = object(map(APPLICATION_KEY, string(), CUSTOMER_KEY, string(),
												USER_KEY, object(map(NAME_KEY, string(), CONTACT_NAME_KEY, string()), NAME_KEY),
												MODULES_KEY, array(module), INSTRUCTIONS_KEY, string()),
											CUSTOMER_KEY, USER_KEY, MODULES_KEY, INSTRUCTIONS_KEY);
		return new AgentTool(DESCRIBE_SYSTEM,
								"Describe the system",
								"Lists the modules you can reach, in menu order, each with the lists (queries, " +
									"document lists and list models, which query reads) and the edit items (a document " +
									"to open) its menu offers, and the documents you can read. Start here.",
								freeze(object(map())),
								freeze(output),
								AgentScope.read);
	}

	/**
	 * Builds the {@value #DESCRIBE_DOCUMENT} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool describeDocument() {
		Map<String, Object> value = object(map(CODE_KEY, string(), DESCRIPTION_KEY, string()), CODE_KEY, DESCRIPTION_KEY);
		Map<String, Object> attribute = object(map(NAME_KEY, string(), DISPLAY_NAME_KEY, string(), DESCRIPTION_KEY, string(),
													TYPE_KEY, string(), REQUIRED_KEY, bool(), LENGTH_KEY, integer(),
													SCALE_KEY, integer(), VALUES_KEY, array(value),
													DOCUMENT_KEY, string(), MODULE_KEY, string()),
												NAME_KEY, DISPLAY_NAME_KEY, TYPE_KEY, REQUIRED_KEY);
		Map<String, Object> query = object(map(MODULE_KEY, string(), QUERY_KEY, string(), DOCUMENT_KEY, string(),
												DESCRIPTION_KEY, string(), UNSUPPORTED_KEY, string(),
												COLUMNS_KEY, array(column())),
											MODULE_KEY, COLUMNS_KEY);
		Map<String, Object> output = object(map(MODULE_KEY, string(), DOCUMENT_KEY, string(), SINGULAR_ALIAS_KEY, string(),
												PLURAL_ALIAS_KEY, string(), DESCRIPTION_KEY, string(), Bean.BIZ_KEY, string(),
												ATTRIBUTES_KEY, array(attribute), QUERIES_KEY, array(query)),
											MODULE_KEY, DOCUMENT_KEY, SINGULAR_ALIAS_KEY, PLURAL_ALIAS_KEY, ATTRIBUTES_KEY, QUERIES_KEY);
		return new AgentTool(DESCRIBE_DOCUMENT,
								"Describe a document",
								"Describes a document you can read: its attributes with their Skyve types, required " +
									"flags, lengths, enumeration values and related documents, and the lists over it " +
									"you can reach, with their columns; a list that cannot be queried says why.",
								freeze(object(map(MODULE_KEY, string(), DOCUMENT_KEY, string()), MODULE_KEY, DOCUMENT_KEY)),
								freeze(output),
								AgentScope.read);
	}

	/**
	 * Builds the {@value #SEARCH_METADATA} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool searchMetadata() {
		Map<String, Object> hit = object(map(KIND_KEY, enumeration(List.of(MODULE_KEY, DOCUMENT_KEY, QUERY_KEY, ATTRIBUTE_KIND)),
												MODULE_KEY, string(), DOCUMENT_KEY, string(), NAME_KEY, string(),
												TITLE_KEY, string()),
											KIND_KEY, MODULE_KEY, NAME_KEY, TITLE_KEY);
		Map<String, Object> text = string();
		text.put("minLength", Integer.valueOf(MIN_SEARCH_TEXT));
		text.put("maxLength", Integer.valueOf(MAX_SEARCH_TEXT));
		return new AgentTool(SEARCH_METADATA,
								"Search the metadata",
								"Finds the modules, documents, lists and attributes you can see whose names, titles, " +
									"aliases or descriptions contain some text, ignoring case: modules first, then " +
									"documents, lists and attributes.",
								freeze(object(map(TEXT_KEY, text, LIMIT_KEY, integer(1, MAX_SEARCH_LIMIT)), TEXT_KEY)),
								freeze(object(map(HITS_KEY, array(hit)), HITS_KEY)),
								AgentScope.read);
	}

	/**
	 * Builds the {@value #QUERY} tool.
	 *
	 * @return the tool; never {@code null}
	 */
	private static @Nonnull AgentTool query() {
		Map<String, Object> input = object(map(MODULE_KEY, string(), QUERY_KEY, string(), DOCUMENT_KEY, string(), MODEL_KEY, string(),
												FILTER_KEY, filters(), SORT_KEY, sorts(),
												START_KEY, integer(0, Integer.MAX_VALUE),
												LIMIT_KEY, integer(1, MAX_QUERY_LIMIT)),
											MODULE_KEY);
		Map<String, Object> row = object(map(Bean.DOCUMENT_ID, string(), Bean.BIZ_KEY, string(), VALUES_KEY, map(SCHEMA_TYPE, OBJECT_TYPE)),
											Bean.DOCUMENT_ID, VALUES_KEY);
		Map<String, Object> output = object(map(MODULE_KEY, string(), QUERY_KEY, string(), MODEL_KEY, string(), DOCUMENT_KEY, string(),
												COLUMNS_KEY, array(column()), ROWS_KEY, array(row),
												START_KEY, integer(), LIMIT_KEY, integer(), TOTAL_ROWS_KEY, integer(),
												MORE_KEY, bool()),
											MODULE_KEY, DOCUMENT_KEY, COLUMNS_KEY, ROWS_KEY, START_KEY, LIMIT_KEY, TOTAL_ROWS_KEY, MORE_KEY);
		return new AgentTool(QUERY,
								"Query a list",
								"Reads a page of rows of a list you can reach: a query by its name, a document's " +
									"default list by the document's name, or a document's list model by the document's " +
									"and the model's names, as a menu names it (give one of query and document; model " +
									"only with document). Filters (all must match) and sorts may name only the list's " +
									"filterable and sortable columns; a date (yyyy-MM-dd) on a dateTime or timestamp " +
									"column compares with that whole day. Rows come as the list shows them, with your " +
									"data permissions applied, in a total order: the list's sort, then bizId; a model's " +
									"in its own order, which may not be stable.",
								freeze(input),
								freeze(output),
								AgentScope.read);
	}

	/**
	 * Returns the schema of a list's filter, as {@value #QUERY} and {@value #ROWS} take it: terms that must all match,
	 * each a binding, an operator and a value.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> filters() {
		Map<String, Object> filterValue = map(SCHEMA_TYPE, List.of(STRING_TYPE, NUMBER_TYPE, BOOLEAN_TYPE, NULL_TYPE, ARRAY_TYPE),
												"items", map(SCHEMA_TYPE, List.of(STRING_TYPE, NUMBER_TYPE, BOOLEAN_TYPE)),
												MAX_ITEMS, Integer.valueOf(MAX_IN_VALUES));
		Map<String, Object> filter = object(map(BINDING_KEY, string(), OP_KEY, enumeration(FilterOp.codes()),
												VALUE_KEY, filterValue),
											BINDING_KEY, OP_KEY);
		Map<String, Object> result = array(filter);
		result.put(MAX_ITEMS, Integer.valueOf(MAX_FILTER_TERMS));
		return result;
	}

	/**
	 * Returns the schema of a list's sort, as {@value #QUERY} and {@value #ROWS} take it: terms in order, each a
	 * binding and a direction.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> sorts() {
		List<String> directions = new ArrayList<>(2);
		for (SortDirection direction : SortDirection.values()) {
			directions.add(direction.name());
		}
		Map<String, Object> sort = object(map(BINDING_KEY, string(), DIRECTION_KEY, enumeration(directions)),
											BINDING_KEY);
		Map<String, Object> result = array(sort);
		result.put(MAX_ITEMS, Integer.valueOf(MAX_SORT_TERMS));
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
		Map<String, Object> c = map(CONVERSATION_KEY, string());
		Map<String, Object> members = array(string());
		members.put(MAX_ITEMS, Integer.valueOf(MAX_MEMBERS));
		Map<String, Object> pair = object(map(BINDING_KEY, string(), VALUE_KEY, value(), MEMBERS_KEY, members, GRID_KEY, string(),
												ROW_KEY, string()),
											BINDING_KEY);
		Map<String, Object> pairs = array(pair);
		pairs.put(MAX_ITEMS, Integer.valueOf(MAX_SET_VALUES));
		Map<String, Object> text = string();
		text.put("minLength", Integer.valueOf(MIN_SEARCH_TEXT));
		text.put("maxLength", Integer.valueOf(MAX_SEARCH_TEXT));
		Map<String, Object> findColumn = object(map(NAME_KEY, string(), TITLE_KEY, string(), TYPE_KEY, string()), NAME_KEY, TITLE_KEY);
		Map<String, Object> findRow = object(map(Bean.DOCUMENT_ID, string(), DESCRIPTION_KEY, string(), VALUES_KEY, map(SCHEMA_TYPE, OBJECT_TYPE)),
												Bean.DOCUMENT_ID, VALUES_KEY);
		Map<String, Object> found = object(map(BINDING_KEY, string(), COLUMNS_KEY, array(findColumn), ROWS_KEY, array(findRow),
												START_KEY, integer(), LIMIT_KEY, integer(), TOTAL_ROWS_KEY, integer(), MORE_KEY, bool()),
											BINDING_KEY, COLUMNS_KEY, ROWS_KEY, START_KEY, LIMIT_KEY, TOTAL_ROWS_KEY, MORE_KEY);
		List<AgentTool> result = new ArrayList<>(readTools);
		result.add(write(OPEN,
							"Open a record",
							"Opens a new record of a document, or an existing one by its bizId, in the view the user " +
								"would see, and answers its observation; its c starts the conversation.",
							object(map(MODULE_KEY, string(), DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string()), MODULE_KEY, DOCUMENT_KEY),
							observation));
		result.add(write(OBSERVE,
							"Observe a record",
							"Answers what the view shows now: its visible fields with their labels, help, groups, " +
								"values and options, its actions (disabled: true on one shown that cannot run now), and " +
								"the messages of the last call.",
							object(c, CONVERSATION_KEY),
							observation));
		result.add(write(SET,
							"Set fields",
							"Sets one field (binding and value) or several in order (values), each as the user would " +
								"type it and leave the field, running the view's handlers; all or nothing. Clear with " +
								"null; set a lookup to the bizId of a row that find answers; set a membership with members, " +
								"the bizIds of its members, from its options. For a cell of an inline " +
								"grid, give the grid's binding as grid, the row's bizId as row, and the column's binding.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), VALUE_KEY, value(), MEMBERS_KEY, members,
											GRID_KEY, string(), ROW_KEY, string(), VALUES_KEY, pairs),
									CONVERSATION_KEY),
							observation));
		result.add(write(GET,
							"Get a field",
							"Answers the observation with the typed value of one field the view shows, enabled or not.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string()), CONVERSATION_KEY, BINDING_KEY),
							observation(true)));
		result.add(write(ACTION,
							"Run an action",
							"Runs one of the custom actions the observation lists, by its name; custom actions only: " +
								"the save and delete tools run Save and Delete. One with confirm text needs confirmed: true; " +
								"one listed disabled is refused disabled.",
							object(map(CONVERSATION_KEY, string(), NAME_KEY, string(), CONFIRMED_KEY, bool()), CONVERSATION_KEY, NAME_KEY),
							observation));
		result.add(write(FIND,
							"Find lookup records",
							"Answers a page of the records a lookup field offers, as its drop-down lists them, " +
								"optionally those containing some text; set the lookup to a row's bizId. Changes nothing.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), TEXT_KEY, text,
										START_KEY, integer(0, Integer.MAX_VALUE), LIMIT_KEY, integer(1, MAX_FIND_LIMIT)),
									CONVERSATION_KEY, BINDING_KEY),
							found));
		result.add(write(SAVE,
							"Save the record",
							"Saves the record as the view's Save does, with its validation, and answers the saved " +
								"record's observation; a Save with confirm text needs confirmed: true. Not while zoomed " +
								"in below the record (zoomedIn): zoom out first.",
							object(map(CONVERSATION_KEY, string(), CONFIRMED_KEY, bool()), CONVERSATION_KEY),
							observation));
		result.add(write(CANCEL,
							"End the conversation",
							"Ends the conversation, discarding what was not saved. In a list grid's record opened in " +
								"this conversation, closes that record unsaved, goes back to the record below and " +
								"answers c. Always runs, whatever the view's Cancel shows.",
							object(c, CONVERSATION_KEY),
							object(map(CANCELLED_KEY, bool(), CONVERSATION_KEY, string()), CANCELLED_KEY)));
		result.add(write(DELETE,
							"Delete the record",
							"Deletes the record as the view's Delete does, which ends the conversation; it needs " +
								"confirmed: true, and then the person's own confirmation. Not while zoomed in below the " +
								"record (zoomedIn). In a list grid's record opened in this conversation, it goes back to " +
								"the record below and answers c.",
							object(map(CONVERSATION_KEY, string(), CONFIRMED_KEY, bool()), CONVERSATION_KEY),
							object(map(DELETED_KEY, bool(), CONVERSATION_KEY, string()), DELETED_KEY)));
		rowTools(result, observation);
		contentTools(result, observation);
		return List.copyOf(result);
	}

	/**
	 * Adds the seven tools of grids and zoom: {@value #ZOOM_IN}, {@value #ZOOM_OUT}, {@value #ADD}, {@value #REMOVE},
	 * {@value #SELECT}, {@value #ROWS} and {@value #OK}.
	 *
	 * @param result the tools so far, to add to; never {@code null}
	 * @param observation the schema of an observation; never {@code null}
	 */
	private static void rowTools(@Nonnull List<AgentTool> result, @Nonnull Map<String, Object> observation) {
		result.add(write(ZOOM_IN,
							"Zoom in",
							"Zooms into a row of a grid (binding and row, the row's bizId), or into an association " +
								"(the binding of a zoomIn widget, or of a lookup to edit its record), and answers its " +
								"view's observation; observe, set, get, find and action then work there until zoomOut. A " +
								"list grid's row opens in a new conversation, whose observation names this one in " +
								"openedFrom, unless the grid continues this conversation, which needs the record's " +
								"changes saved first (disabled). Refused notForAgents where leaving the zoom would run " +
								"an action whose policy is never.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), ROW_KEY, string()), CONVERSATION_KEY, BINDING_KEY),
							observation));
		result.add(write(ZOOM_OUT,
							"Zoom out",
							"Leaves the zoomed-in row or record as the view's ZoomOut does: checks it (refused invalid " +
								"with its messages, still zoomed in), keeps it in the record below, runs that view's " +
								"handlers, and answers its observation. Refused notZoomedIn at the record itself, and " +
								"disabled when the observation lists ZoomOut disabled.",
							object(map(CONVERSATION_KEY, string()), CONVERSATION_KEY),
							observation));
		result.add(write(ADD,
							"Add a row",
							"Adds a new row to a grid (by its binding, or a list grid's name) and zooms into it, unless " +
								"the grid is inline; or a new record for a lookup (by its binding), attached to it and " +
								"zoomed into. A list grid's new record opens as zoomIn says, also needing the record's " +
								"changes saved first when it continues this conversation. A data grid's added " +
								"handlers are not run, as neither browser runs them. Refused notForAgents where " +
								"leaving the zoom would run an action whose policy is never.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string()), CONVERSATION_KEY, BINDING_KEY),
							observation));
		result.add(write(REMOVE,
							"Remove a row",
							"Removes a row of a grid (binding and row), or, with neither, the data grid row " +
								"zoomed into when its observation lists Remove, which zooms out; runs the bizlet's " +
								"Remove and the grid's removed handlers. An association is cleared by setting its " +
								"field to null, not removed. Nothing is deleted from the database until the " +
								"record is saved.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), ROW_KEY, string()), CONVERSATION_KEY),
							observation));
		result.add(write(SELECT,
							"Select a row",
							"Selects a row of a grid (binding, or a list grid's name, and row), as clicking it does: " +
								"runs the grid's selected handlers. Without row, clears the grid's selection as its " +
								"Deselect does: runs its selected handlers, except that a grid that keeps the selected " +
								"row's id and has none selected runs nothing.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), ROW_KEY, string()),
									CONVERSATION_KEY, BINDING_KEY),
							observation));
		result.add(write(ROWS,
							"Read a grid's rows",
							"Answers the observation with a page of a grid's rows (binding, or a list grid's name), " +
								"from offset, at most " + MAX_ROWS_LIMIT + "; a list grid's rows may be filtered and " +
								"sorted on its filterable and sortable columns as query takes them, unless its list " +
								"cannot be filtered (badRequest). A list grid over a query pages in a " +
								"stable order (bizId breaks ties); one over a model pages in the model's own order, " +
								"which may not be stable. Changes nothing.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), FILTER_KEY, filters(), SORT_KEY, sorts(),
											OFFSET_KEY, integer(0, Integer.MAX_VALUE), LIMIT_KEY, integer(1, MAX_ROWS_LIMIT)),
									CONVERSATION_KEY, BINDING_KEY),
							observation));
		result.add(write(OK,
							"Save and close",
							"Saves the record as the view's OK does, with its validation, and ends the conversation; " +
								"answers saved and the record's bizId. One with confirm text needs confirmed: true. Not " +
								"while zoomed in below the record (zoomedIn). In a list grid's record opened in this " +
								"conversation, it goes back to the record below and answers c.",
							object(map(CONVERSATION_KEY, string(), CONFIRMED_KEY, bool()), CONVERSATION_KEY),
							object(map(SAVED_KEY, bool(), Bean.DOCUMENT_ID, string(), CONVERSATION_KEY, string()), SAVED_KEY, Bean.DOCUMENT_ID)));
		result.add(write(ANSWER,
							"Answer a question",
							"Answers the question a call asked (refused questionPending, its pendingQuestion shown by " +
								"observe too) with the code of one of its buttons, which runs that call again as it was " +
								"made (what it did outside its transaction before it asked runs again too), and " +
								"answers what it answers; a call that asks again is refused questionPending " +
								"with its next question. Ask your user which button they choose, and do not guess: the " +
								"question is theirs. A button in aborts ends the call with nothing run, and answers " +
								"the observation. An answer for another or an expired question is refused " +
								"confirmationExpired.",
							object(map(CONVERSATION_KEY, string(), ID_KEY, string(), CODE_KEY, enumeration(BUTTON_CODES)),
									CONVERSATION_KEY, ID_KEY, CODE_KEY),
							answered(observation)));
	}

	/**
	 * Returns the schema of what {@value #ANSWER} answers: what the call it runs again answers, an observation, or
	 * {@value #OK}'s or {@value #DELETE}'s result; so any of their fields, none required.
	 *
	 * @param observation the observation's schema; never {@code null}
	 * @return the schema; never {@code null}
	 */
	@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
	private static @Nonnull Map<String, Object> answered(@Nonnull Map<String, Object> observation) {
		Map<String, Object> properties = new LinkedHashMap<>((Map<String, Object>) observation.get("properties"));
		properties.put(SAVED_KEY, bool());
		properties.put(DELETED_KEY, bool());
		return object(properties);
	}

	/**
	 * Adds the two tools of content fields: {@value #ATTACH} and {@value #DOWNLOAD}. The base64 an {@value #ATTACH}
	 * takes is at most that of a file at the content upload limit, as the tools are first built, so that a client can
	 * refuse a larger file before sending it.
	 *
	 * @param result the tools so far, to add to; never {@code null}
	 * @param observation the schema of an observation; never {@code null}
	 */
	private static void contentTools(@Nonnull List<AgentTool> result, @Nonnull Map<String, Object> observation) {
		// the base64 of a file at the content upload limit, the most a write token's body carries
		Map<String, Object> base64 = string();
		base64.put("maxLength", Integer.valueOf((int) Math.min(AgentContent.maximumAttachBase64Length(), Integer.MAX_VALUE)));
		result.add(write(ATTACH,
							"Attach a file",
							"Stores a file (fileName, contentType, and its bytes as base64) and sets a content or " +
								"image field to it, as the user would upload it in a browser: the same limits on its " +
								"size, name and kind (tooLarge for one too big), then the field's handlers run as for " +
								"set. The file is stored at once, outside the call: if the call is refused or held " +
								"after that, or repeated when the person confirms or answers it, the stored copy no " +
								"record points to is removed by Skyve later. Clear a field by setting it to null. Not " +
								"for a signature (notForAgents).",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string(), AgentContent.FILE_NAME_KEY, string(),
											AgentContent.CONTENT_TYPE_KEY, string(), BASE64_KEY, base64),
									CONVERSATION_KEY, BINDING_KEY, AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, BASE64_KEY),
							observation));
		result.add(write(DOWNLOAD,
							"Download a file",
							"Answers the file of a content or image field the view shows: a PNG, JPEG, GIF or " +
								"WebP image as an image, a text, JSON, XML or CSV file in UTF-8 as an embedded resource " +
								"with its text, any other file as an embedded resource with its bytes; with its binding, " +
								"fileName, contentType and size. At most " + AgentContent.DOWNLOAD_MAXIMUM_BYTES +
								" bytes (tooLarge). Changes nothing.",
							object(map(CONVERSATION_KEY, string(), BINDING_KEY, string()), CONVERSATION_KEY, BINDING_KEY),
							object(map(BINDING_KEY, string(), AgentContent.FILE_NAME_KEY, string(), AgentContent.CONTENT_TYPE_KEY, string(),
											AgentContent.SIZE_KEY, integer()),
									BINDING_KEY, AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, AgentContent.SIZE_KEY)));
	}

	/**
	 * Builds a conversation tool, which needs {@link AgentScope#write}.
	 *
	 * @param name the tool's name; never {@code null}
	 * @param title the tool's title; never {@code null}
	 * @param description the tool's description; never {@code null}
	 * @param input the tool's input schema; never {@code null}
	 * @param output the tool's output schema; never {@code null}
	 * @return the tool, its schemas unmodifiable; never {@code null}
	 */
	private static @Nonnull AgentTool write(@Nonnull String name,
											@Nonnull String title,
											@Nonnull String description,
											@Nonnull Map<String, Object> input,
											@Nonnull Map<String, Object> output) {
		return new AgentTool(name, title, description, freeze(input), freeze(output), AgentScope.write);
	}

	/**
	 * Returns the schema of an observation, as the conversation tools answer it.
	 *
	 * @param value whether the observation holds a field's {@code value}, as {@value #GET} answers it
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> observation(boolean value) {
		Map<String, Object> field = object(map(BINDING_KEY, string(), LABEL_KEY, string(), HELP_KEY, string(), GROUP_KEY, array(string()),
												TYPE_KEY, string(), VALUE_KEY, observedValue(), REQUIRED_KEY, bool(), DISABLED_KEY, bool(),
												OPTIONS_KEY, array(option()), OPTIONS_TRUNCATED_KEY, bool(), LOOKUP_KEY, string(),
												DESCRIPTION_KEY, string(), MEMBERS_KEY, array(string())),
											BINDING_KEY, LABEL_KEY, TYPE_KEY, REQUIRED_KEY, DISABLED_KEY);
		Map<String, Object> display = object(map(KIND_KEY, enumeration(DISPLAY_KINDS), BINDING_KEY, string(),
												TEXT_KEY, string(), GROUP_KEY, array(string())),
											KIND_KEY, TEXT_KEY);
		Map<String, Object> action = object(map(NAME_KEY, string(), LABEL_KEY, string(), AgentRefusal.CONFIRM_KEY, string(),
												POLICY_KEY, enumeration(List.of(AgentPolicy.human.name(), AgentPolicy.never.name())),
												DISABLED_KEY, bool()),
											NAME_KEY, LABEL_KEY);
		Map<String, Object> message = object(map(SEVERITY_KEY, string(), SUMMARY_KEY, string()), SEVERITY_KEY);
		Map<String, Object> frame = object(map(BINDING_KEY, string(), ROW_KEY, string(), DOCUMENT_KEY, string(), TITLE_KEY, string()),
											BINDING_KEY, DOCUMENT_KEY, TITLE_KEY);
		Map<String, Object> override = object(map(BINDING_KEY, string(), DISABLED_KEY, bool(), INVISIBLE_KEY, bool()), BINDING_KEY);
		Map<String, Object> question = object(map(ID_KEY, string(), TITLE_KEY, string(), MESSAGE_KEY, string(),
													BUTTONS_KEY, array(enumeration(BUTTON_CODES)), ABORTS_KEY, array(enumeration(BUTTON_CODES))),
												ID_KEY, TITLE_KEY, MESSAGE_KEY, BUTTONS_KEY);
		Map<String, Object> properties = map(CONVERSATION_KEY, string(), TITLE_KEY, string(), MODULE_KEY, string(),
												DOCUMENT_KEY, string(), Bean.DOCUMENT_ID, string(), CREATED_KEY, bool(),
												PERSISTED_KEY, bool(), ZOOM_KEY, array(frame), FIELDS_KEY, array(field),
												ACTIONS_KEY, array(action), MESSAGES_KEY, array(message), GRIDS_KEY, array(grid()),
												DISPLAY_KEY, array(display), CLIENT_OVERRIDES_KEY, array(override), OPENED_FROM_KEY, string(),
												AgentRefusal.PENDING_QUESTION_KEY, question);
		List<String> required = new ArrayList<>(List.of(CONVERSATION_KEY, TITLE_KEY, MODULE_KEY, DOCUMENT_KEY, Bean.DOCUMENT_ID,
														CREATED_KEY, PERSISTED_KEY, FIELDS_KEY, ACTIONS_KEY, MESSAGES_KEY));
		if (value) {
			properties.put(VALUE_KEY, observedValue());
			required.add(VALUE_KEY);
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
		Map<String, Object> column = object(map(BINDING_KEY, string(), LABEL_KEY, string(), TYPE_KEY, string(), EDITABLE_KEY, bool(),
													SORTABLE_KEY, bool(), FILTERABLE_KEY, bool(), OPTIONS_KEY, array(option()),
													OPTIONS_TRUNCATED_KEY, bool()),
												BINDING_KEY, LABEL_KEY, EDITABLE_KEY);
		Map<String, Object> row = object(map(Bean.DOCUMENT_ID, string(), MODULE_KEY, string(), DOCUMENT_KEY, string(),
												PARENT_ID_KEY, string(), VALUES_KEY, map(SCHEMA_TYPE, OBJECT_TYPE),
												CAN_ZOOM_KEY, bool(), CAN_REMOVE_KEY, bool()),
											Bean.DOCUMENT_ID, VALUES_KEY, CAN_ZOOM_KEY, CAN_REMOVE_KEY);
		List<String> kinds = List.of(DATA_GRID_KIND, DATA_REPEATER_KIND, LIST_GRID_KIND, LIST_REPEATER_KIND, TREE_GRID_KIND);
		return object(map(BINDING_KEY, string(), NAME_KEY, string(), KIND_KEY, enumeration(kinds), LABEL_KEY, string(),
							QUERY_KEY, string(), MODEL_KEY, string(), INLINE_KEY, bool(), CAN_ADD_KEY, bool(),
							CAN_SELECT_KEY, bool(), COLUMNS_KEY, array(column), ROWS_KEY, array(row), OFFSET_KEY, integer(),
							TOTAL_KEY, integer(), TRUNCATED_KEY, bool()),
						KIND_KEY, INLINE_KEY, CAN_ADD_KEY, CAN_SELECT_KEY, COLUMNS_KEY, ROWS_KEY, TOTAL_KEY, TRUNCATED_KEY);
	}

	/**
	 * Returns the schema of an option of a field or a data grid's column: a domain value's code and description.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> option() {
		return object(map(CODE_KEY, string(), DESCRIPTION_KEY, string()), CODE_KEY, DESCRIPTION_KEY);
	}

	/**
	 * Returns the schema of a list's column, as {@value #DESCRIBE_DOCUMENT} and {@value #QUERY} answer it.
	 *
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> column() {
		return object(map(NAME_KEY, string(), BINDING_KEY, string(), TITLE_KEY, string(), TYPE_KEY, string(),
							HIDDEN_KEY, bool(), SORTABLE_KEY, bool(), FILTERABLE_KEY, bool()),
						NAME_KEY, TITLE_KEY, SORTABLE_KEY, FILTERABLE_KEY);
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
	 * Returns the schema of a JSON object with only the given properties.
	 *
	 * @param properties the properties' schemas by name; never {@code null}
	 * @param required the properties that must be present; never {@code null}
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> object(@Nonnull Map<String, Object> properties, @Nonnull String... required) {
		Map<String, Object> result = map(SCHEMA_TYPE, OBJECT_TYPE, "properties", properties);
		if (required.length > 0) {
			result.put(REQUIRED_KEY, List.of(required));
		}
		result.put("additionalProperties", Boolean.FALSE);
		return result;
	}

	/**
	 * Returns the schema of a binding's value as {@link AgentValues} writes and reads it: a string, number, boolean or
	 * {@code null}.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> value() {
		return map(SCHEMA_TYPE, List.of(STRING_TYPE, NUMBER_TYPE, BOOLEAN_TYPE, NULL_TYPE));
	}

	/**
	 * Returns the schema of a field's value as the observation and {@value #GET} give it: a value as {@link #value()}
	 * gives it, or for a content or image field, an object of its file's {@code fileName}, {@code contentType} and
	 * {@code size}.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> observedValue() {
		return map(SCHEMA_TYPE, List.of(STRING_TYPE, NUMBER_TYPE, BOOLEAN_TYPE, OBJECT_TYPE, NULL_TYPE));
	}

	/**
	 * Returns the schema of a JSON array.
	 *
	 * @param items the schema of each item; never {@code null}
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> array(@Nonnull Map<String, Object> items) {
		return map(SCHEMA_TYPE, ARRAY_TYPE, "items", items);
	}

	/**
	 * Returns the schema of a JSON string.
	 *
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> string() {
		return map(SCHEMA_TYPE, STRING_TYPE);
	}

	/**
	 * Returns the schema of a JSON string that is one of some values.
	 *
	 * @param values the values; never {@code null}
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> enumeration(@Nonnull List<String> values) {
		return map(SCHEMA_TYPE, STRING_TYPE, "enum", values);
	}

	/**
	 * Returns the schema of a JSON boolean.
	 *
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> bool() {
		return map(SCHEMA_TYPE, BOOLEAN_TYPE);
	}

	/**
	 * Returns the schema of a JSON integer.
	 *
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> integer() {
		return map(SCHEMA_TYPE, INTEGER_TYPE);
	}

	/**
	 * Returns the schema of a JSON integer in a range.
	 *
	 * @param min the smallest value allowed
	 * @param max the largest value allowed
	 * @return the schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> integer(int min, int max) {
		return map(SCHEMA_TYPE, INTEGER_TYPE, "minimum", Integer.valueOf(min), "maximum", Integer.valueOf(max));
	}

	/**
	 * Returns a map of keys and values in the order given, so that a schema is written in a readable order.
	 *
	 * @param keysAndValues the keys (strings) each followed by its value; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> map(@Nonnull Object... keysAndValues) {
		Map<String, Object> result = new LinkedHashMap<>(keysAndValues.length);
		for (int i = 0; i < keysAndValues.length; i += 2) {
			result.put((String) keysAndValues[i], keysAndValues[i + 1]);
		}
		return result;
	}
}
