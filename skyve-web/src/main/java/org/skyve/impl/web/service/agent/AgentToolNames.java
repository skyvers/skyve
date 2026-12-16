package org.skyve.impl.web.service.agent;

/**
 * The words of the agent tools' contract, in one place for the engine that answers them and the clients that call them
 * (the SAIL engine executor and its endpoints): the tools' names, their arguments' and answers' keys, the kinds they
 * name, and the limits their input schemas publish. A rename or a new limit here is a compile-time change for every
 * caller, so a client cannot keep an old copy.
 *
 * <p>Threading: constants only.
 */
public final class AgentToolNames {
	/** The tool that maps what the user can reach. */
	public static final String DESCRIBE_SYSTEM = "describeSystem";
	/** The tool that describes one document. */
	public static final String DESCRIBE_DOCUMENT = "describeDocument";
	/** The tool that searches the names, titles and descriptions of what the user can see. */
	public static final String SEARCH_METADATA = "searchMetadata";
	/** The tool that reads rows of a list. */
	public static final String QUERY = "query";
	/** The conversation tool that opens a new or existing record in its view. */
	public static final String OPEN = "open";
	/** The conversation tool that observes the record in its view. */
	public static final String OBSERVE = "observe";
	/** The conversation tool that sets one or more fields. */
	public static final String SET = "set";
	/** The conversation tool that reads one field. */
	public static final String GET = "get";
	/** The conversation tool that runs one of the view's actions. */
	public static final String ACTION = "action";
	/** The conversation tool that finds the records a lookup offers. */
	public static final String FIND = "find";
	/** The conversation tool that saves the record. */
	public static final String SAVE = "save";
	/** The conversation tool that ends the conversation, discarding what was not saved. */
	public static final String CANCEL = "cancel";
	/** The conversation tool that deletes the record. */
	public static final String DELETE = "delete";
	/** The conversation tool that zooms into a grid's row or an association. */
	public static final String ZOOM_IN = "zoomIn";
	/** The conversation tool that zooms out of the current frame, back to the one it was zoomed into from. */
	public static final String ZOOM_OUT = "zoomOut";
	/** The conversation tool that adds a row to a grid, or a new record to a lookup. */
	public static final String ADD = "add";
	/** The conversation tool that removes a grid's row, or the data grid row zoomed into. */
	public static final String REMOVE = "remove";
	/** The conversation tool that selects a grid's row. */
	public static final String SELECT = "select";
	/** The conversation tool that reads more rows of a grid than the observation shows. */
	public static final String ROWS = "rows";
	/** The conversation tool that saves the record as the view's OK does, and ends the conversation. */
	public static final String OK = "ok";
	/** The conversation tool that stores a file and sets a content field to it. */
	public static final String ATTACH = "attach";
	/** The conversation tool that answers a content field's file. */
	public static final String DOWNLOAD = "download";
	/** The conversation tool that answers the question a call asked, and runs that call again. */
	public static final String ANSWER = "answer";
	/** The read tool that lists the agent tasks the user may run. */
	public static final String SEARCH_TASKS = "searchTasks";
	/** The read tool that describes an agent task: its contract, with its inputs' and outputs' JSON Schemas. */
	public static final String DESCRIBE_TASK = "describeTask";
	/** The tool that runs an agent task, as the user, through the views. */
	public static final String RUN_TASK = "runTask";
	/** The tool that ends a task run: commits a previewed one by running the rest, or discards one that waits. */
	public static final String END_TASK = "endTask";
	/**
	 * The tool that drafts a task from what the agent did in this session: the session log's calls of a conversation and
	 * those it opened, as task XML with the decisions left to the agent and the person, and the steps it could not carry.
	 */
	public static final String DRAFT_TASK = "draftTask";

	// the names of arguments and of the fields of results, which the tools share
	/** The argument or result field {@value}. */
	public static final String MODULE_KEY = "module";
	/** The argument or result field {@value}. */
	public static final String DOCUMENT_KEY = "document";
	/** The argument or result field {@value}. */
	public static final String QUERY_KEY = "query";
	/** The argument or result field {@value}. */
	public static final String TITLE_KEY = "title";
	/** The argument or result field {@value}. */
	public static final String DESCRIPTION_KEY = "description";
	/** The argument or result field {@value}. */
	public static final String BINDING_KEY = "binding";
	/** The argument or result field {@value}. */
	public static final String START_KEY = "start";
	/** The argument or result field {@value}. */
	public static final String LIMIT_KEY = "limit";
	/** The argument or result field {@value}. */
	public static final String FILTER_KEY = "filter";
	/** The argument or result field {@value}. */
	public static final String SORT_KEY = "sort";
	/** The argument or result field {@value}. */
	public static final String VALUES_KEY = "values";
	/** The argument or result field {@value}. */
	public static final String COLUMNS_KEY = "columns";
	/** The argument or result field {@value}. */
	public static final String REQUIRED_KEY = "required";
	/** The argument or result field {@value}. */
	public static final String SINGULAR_ALIAS_KEY = "singularAlias";
	/** The argument or result field {@value}. */
	public static final String PLURAL_ALIAS_KEY = "pluralAlias";
	/** The argument or result field {@value}. */
	public static final String NAME_KEY = "name";
	/** The field {@value} of an observation's field or action: what the view labels it. */
	public static final String LABEL_KEY = "label";
	/** The argument or result field {@value}. */
	public static final String ROWS_KEY = "rows";
	/** The argument or result field {@value}. */
	public static final String KIND_KEY = "kind";
	/** The result field {@value}, which says why a list cannot be queried. */
	public static final String UNSUPPORTED_KEY = "unsupported";
	/** The result field {@value}. */
	public static final String APPLICATION_KEY = "application";
	/** The result field {@value}. */
	public static final String CUSTOMER_KEY = "customer";
	/** The result field {@value}. */
	public static final String USER_KEY = "user";
	/** The result field {@value}. */
	public static final String CONTACT_NAME_KEY = "contactName";
	/** The result field {@value}. */
	public static final String MODULES_KEY = "modules";
	/** The result field {@value}. */
	public static final String INSTRUCTIONS_KEY = "instructions";
	/** The result field {@value}: the expression guide's core, for writing expressions the gate accepts. */
	public static final String EXPRESSIONS_KEY = "expressions";
	/**
	 * The argument {@value} of {@value #DESCRIBE_SYSTEM}: {@code true} for the expression guide's full lists, which the
	 * result gives in the field of the same name.
	 */
	public static final String EXPRESSION_LISTS_KEY = "expressionLists";
	/** The result field {@value}. */
	public static final String LISTS_KEY = "lists";
	/** The result field {@value}, the titles of the menu groups a list or an edit item is in. */
	public static final String PATH_KEY = "path";
	/** The result field {@value}, a module's menu items that open a document. */
	public static final String EDITS_KEY = "edits";
	/** The result field {@value}. */
	public static final String DOCUMENTS_KEY = "documents";
	/** The result field {@value}. */
	public static final String ATTRIBUTES_KEY = "attributes";
	/** The result field {@value}. */
	public static final String QUERIES_KEY = "queries";
	/** The result field {@value}, an attribute's display name. */
	public static final String DISPLAY_NAME_KEY = "displayName";
	/** The result field {@value}, a Skyve attribute type. */
	public static final String TYPE_KEY = "type";
	/** The result field {@value}. */
	public static final String LENGTH_KEY = "length";
	/** The result field {@value}. */
	public static final String SCALE_KEY = "scale";
	/** The result field {@value}, an enumeration value's code; and the argument of {@value #ANSWER}, a button's code. */
	public static final String CODE_KEY = "code";
	/** The result field {@value}. */
	public static final String HIDDEN_KEY = "hidden";
	/** The result field {@value}. */
	public static final String SORTABLE_KEY = "sortable";
	/** The result field {@value}. */
	public static final String FILTERABLE_KEY = "filterable";
	/** The result field {@value}. */
	public static final String TOTAL_ROWS_KEY = "totalRows";
	/** The result field {@value}, whether there are rows after the page. */
	public static final String MORE_KEY = "more";
	/** The result field {@value}. */
	public static final String HITS_KEY = "hits";
	/** The argument {@value} of {@value #SEARCH_METADATA}. */
	public static final String TEXT_KEY = "text";
	/** The kind of a search hit that is an attribute, beside {@value #MODULE_KEY}, {@value #DOCUMENT_KEY} and {@value #QUERY_KEY}. */
	public static final String ATTRIBUTE_KIND = "attribute";
	/** The field {@value} of a filter term. */
	public static final String OP_KEY = "op";
	/** The field {@value} of a filter term. */
	public static final String VALUE_KEY = "value";
	/** The field {@value} of a sort term. */
	public static final String DIRECTION_KEY = "direction";
	/** The argument or result field {@value}: a conversation's web id. */
	public static final String CONVERSATION_KEY = "c";
	/** The argument {@value} of {@value #ACTION} and {@value #DELETE}. */
	public static final String CONFIRMED_KEY = "confirmed";
	/** The result field {@value} of {@value #DELETE}. */
	public static final String DELETED_KEY = "deleted";
	/** The result field {@value} of {@value #CANCEL}. */
	public static final String CANCELLED_KEY = "cancelled";
	/** The observation field {@value}: whether the bean is new in this conversation. */
	public static final String CREATED_KEY = "created";
	/** The observation field {@value}: whether the bean is in the database. */
	public static final String PERSISTED_KEY = "persisted";
	/** The observation field {@value}: the view's fields. */
	public static final String FIELDS_KEY = "fields";
	/** The observation field {@value}: the actions the view offers. */
	public static final String ACTIONS_KEY = "actions";
	/**
	 * The field {@value} of an observed action: its agent policy, {@code human} (the person is asked before it
	 * runs) or {@code never} (no agent may run it); absent when it is {@code allow}.
	 */
	public static final String POLICY_KEY = "policy";
	/** The observation field {@value}: the messages and growls since the last observation. */
	public static final String MESSAGES_KEY = "messages";
	/** The field {@value} of an observed field: its help text. */
	public static final String HELP_KEY = "help";
	/** The field {@value} of an observed field, display widget or tab: the titles of the borders and tabs it sits in. */
	public static final String GROUP_KEY = "group";
	/** The field {@value} of an observed field, action or tab: whether it is disabled. */
	public static final String DISABLED_KEY = "disabled";
	/** The field {@value} of an observed field: the values a combo or radio group offers. */
	public static final String OPTIONS_KEY = "options";
	/** The field {@value} of an observed field: whether there were more options than it lists. */
	public static final String OPTIONS_TRUNCATED_KEY = "optionsTruncated";
	/** The field {@value} of an observed field: the query or model {@value #FIND} searches for it. */
	public static final String LOOKUP_KEY = "lookup";
	/** The field {@value} of a message: its severity. */
	public static final String SEVERITY_KEY = "severity";
	/** The field {@value} of a message: its text. */
	public static final String SUMMARY_KEY = "summary";
	/** The argument or field {@value}: a grid row's bizId. */
	public static final String ROW_KEY = "row";
	/** The argument {@value} of {@value #SET}: the grid an inline cell is in. */
	public static final String GRID_KEY = "grid";
	/** The argument or grid field {@value} of {@value #ROWS}: the first row, from 0. */
	public static final String OFFSET_KEY = "offset";
	/** The observation field {@value}: the path from the record to the current frame, outermost first. */
	public static final String ZOOM_KEY = "zoom";
	/** The observation field {@value}: the grids of the current frame's view. */
	public static final String GRIDS_KEY = "grids";
	/**
	 * The observation field {@value}: what SmartClient's client-only event actions ({@code setDisabled},
	 * {@code setInvisible}, {@code toggleDisabled}, {@code toggleVisibility}) changed on the view since its last server
	 * answer, by binding; absent when they changed nothing. The fields already show the result.
	 */
	public static final String CLIENT_OVERRIDES_KEY = "clientOverrides";
	/**
	 * The observation field {@value}: the view's visible display widgets (blurbs, labels, links and progress bars), in
	 * view order, each with its kind, its binding when it shows a binding's value, its text and its group; read only.
	 */
	public static final String DISPLAY_KEY = "display";
	/**
	 * The observation field {@value}: the view's visible tabs, in view order, each with its title, its group (the
	 * titles of the tabs and titled boxes around it, outermost first) and {@value #DISABLED_KEY} when it is disabled;
	 * absent when the view shows no tab. A hidden tab is left out.
	 */
	public static final String TABS_KEY = "tabs";
	/**
	 * The argument, or field of an observed membership ({@code listMembership} or {@code checkMembership}), {@value}:
	 * its members' bizIds, in order; the field's options are its candidates.
	 */
	public static final String MEMBERS_KEY = "members";
	/** The field {@value} of a client override: whether its field is forced hidden ({@code true}) or shown. */
	public static final String INVISIBLE_KEY = "invisible";
	/** The observation field {@value}: the conversation the agent opened this one from, by a list grid's zoom or add. */
	public static final String OPENED_FROM_KEY = "openedFrom";
	/** The argument {@value} of {@value #ATTACH}: the file's bytes in base64. */
	public static final String BASE64_KEY = "base64";
	/** The result field {@value} of {@value #OK}. */
	public static final String SAVED_KEY = "saved";
	/** The field {@value} of a grid: a list grid's model. */
	public static final String MODEL_KEY = "model";
	/** The field {@value} of a grid: whether its cells are edited in the grid. */
	public static final String INLINE_KEY = "inline";
	/** The field {@value} of a grid: whether it offers add. */
	public static final String CAN_ADD_KEY = "canAdd";
	/** The field {@value} of a grid: whether it offers select. */
	public static final String CAN_SELECT_KEY = "canSelect";
	/** The field {@value} of a grid's row: whether it offers zoom. */
	public static final String CAN_ZOOM_KEY = "canZoom";
	/** The field {@value} of a grid's row: whether it offers remove. */
	public static final String CAN_REMOVE_KEY = "canRemove";
	/** The field {@value} of a grid's column: whether its cells can be set inline. */
	public static final String EDITABLE_KEY = "editable";
	/** The field {@value} of a grid: how many rows it has. */
	public static final String TOTAL_KEY = "total";
	/** The field {@value} of a grid: whether it has rows after those shown. */
	public static final String TRUNCATED_KEY = "truncated";
	/** The field {@value} of a tree grid's row: its parent's bizId. */
	public static final String PARENT_ID_KEY = "parentId";
	/** The kind of a grid that is a data grid. */
	public static final String DATA_GRID_KIND = "dataGrid";
	/** The kind of a grid that is a data repeater, which offers nothing. */
	public static final String DATA_REPEATER_KIND = "dataRepeater";
	/** The kind of a grid that is a list grid. */
	public static final String LIST_GRID_KIND = "listGrid";
	/** The kind of a grid that is a list repeater, which offers nothing. */
	public static final String LIST_REPEATER_KIND = "listRepeater";
	/** The kind of a grid that is a tree grid, a list grid whose rows have parents. */
	public static final String TREE_GRID_KIND = "treeGrid";
	/** The argument of {@value #ANSWER}, and the result field {@value} of a pending question: the question's id. */
	public static final String ID_KEY = "id";
	/** The result field {@value} of a pending question: what it asks, as plain text. */
	public static final String MESSAGE_KEY = "message";
	/** The result field {@value} of a pending question: its buttons' codes, in order. */
	public static final String BUTTONS_KEY = "buttons";
	/** The result field {@value} of a pending question: the codes of its buttons that end the call with nothing run. */
	public static final String ABORTS_KEY = "aborts";
	/** The argument or result field {@value}: a task's key, such as {@code kitchensink.Claim}. */
	public static final String TASK_KEY = "task";
	/** The result field {@value}: tasks. */
	public static final String TASKS_KEY = "tasks";
	/** The argument or result field {@value}: a task's inputs (their values, or their JSON Schema). */
	public static final String INPUTS_KEY = "inputs";
	/** The result field {@value}: a task's outputs (their values, or their JSON Schema). */
	public static final String OUTPUTS_KEY = "outputs";
	/** The result field {@value}: examples of what a task is for. */
	public static final String EXAMPLES_KEY = "examples";
	/** The result field {@value}: where a task is kept ({@code file}, {@code saved} or {@code system}). */
	public static final String STORE_KEY = "store";
	/** The result field {@value}: the user name of a saved task's owner, shown beside its key and title. */
	public static final String OWNER_KEY = "owner";
	/** The argument or result field {@value}: what a task can change ({@code reads} to {@code external}). */
	public static final String EFFECT_KEY = "effect";
	/** The result field {@value}: how a run of a task is confirmed ({@code none}, {@code preview} or {@code human}). */
	public static final String CONFIRM_KEY = "confirm";
	/** The result field {@value}: the views' confirm texts a task's steps meet. */
	public static final String CONFIRMS_KEY = "confirms";
	/** The result field {@value}: what a task's steps meet that holds for the person. */
	public static final String HOLDS_KEY = "holds";
	/**
	 * The result field {@value}: whether a task's steps were scanned for {@value #CONFIRMS_KEY} and
	 * {@value #HOLDS_KEY}; {@code false} for a Java task, a task calling one, or a task that does not validate, whose
	 * lists are then not what a run can meet.
	 */
	public static final String SCANNED_KEY = "scanned";
	/** The result field {@value}: the problems of a task that does not validate. */
	public static final String INVALID_KEY = "invalid";
	/** The result field {@value}: a task run's id. */
	public static final String RUN_KEY = "run";
	/** The result field {@value}: how a task run ended. */
	public static final String STATUS_KEY = "status";
	/** The {@value #STATUS_KEY} {@value} of a task run that ran to its end. */
	public static final String DONE_STATUS = "done";
	/** The {@value #STATUS_KEY} {@value} of a task run that stopped before its first committing statement. */
	public static final String PREVIEWED_STATUS = "previewed";
	/** The {@value #STATUS_KEY} {@value} of a previewed task run ended without committing. */
	public static final String DISCARDED_STATUS = "discarded";
	/** The result field {@value}: a previewed run's conversations, each with its changes. */
	public static final String PENDING_KEY = "pending";
	/** The result field {@value}: the step a previewed run stopped before. */
	public static final String STOPPED_BEFORE_KEY = "stoppedBefore";
	/** The argument {@value} of {@value #END_TASK}: {@code true} to run the rest, {@code false} to discard. */
	public static final String COMMIT_KEY = "commit";
	/** The argument {@value} of {@value #OBSERVE}, and its result field: the conversation's changes, as it would commit them. */
	public static final String CHANGES_KEY = "changes";
	/** The result field {@value}: how many changes {@value #CHANGES_KEY} does not list, as no frame shows them. */
	public static final String HIDDEN_CHANGES_KEY = "hiddenChanges";
	/** The result field {@value}: a changed value's value before. */
	public static final String FROM_KEY = "from";
	/** The result field {@value}: a changed value's value now. */
	public static final String TO_KEY = "to";
	/** The result field {@value}: the rows a collection gained. */
	public static final String ADDED_KEY = "added";
	/** The result field {@value}: the rows a collection lost. */
	public static final String REMOVED_KEY = "removed";
	/** The result field {@value}: how many tasks match, over all pages. */
	public static final String TOTAL_TASKS_KEY = "totalTasks";
	/** The JSON Schema extension keyword {@value}: an input's Skyve shape, for a form drawn from the contract. */
	public static final String X_SKYVE_KEY = "x-skyve";
	/**
	 * What parts a surfaced task's tool name, {@code <module>_<Name>}, the task's name having none (the validator's
	 * {@code surfaceName} rule): the tools named here are camelCase and none has it, so a name that has it is a surfaced
	 * task's, never a fixed tool's.
	 */
	public static final String SURFACED_SEPARATOR = "_";

	// the limits the input schemas publish
	/** The most rows a page of {@value #QUERY} answers. */
	public static final int MAX_QUERY_LIMIT = 100;
	/** The most tasks a page of {@value #SEARCH_TASKS} answers. */
	public static final int MAX_TASKS_LIMIT = 50;
	/** The tasks a page of {@value #SEARCH_TASKS} answers when the call does not say. */
	public static final int DEFAULT_TASKS_LIMIT = 20;
	/** The most tasks {@value #DESCRIBE_SYSTEM} lists. */
	public static final int MAX_SYSTEM_TASKS = 20;
	/** The rows a page of {@value #QUERY} answers when the call does not say. */
	public static final int DEFAULT_QUERY_LIMIT = 25;
	/** The most values an {@code in} filter of {@value #QUERY} takes. */
	public static final int MAX_IN_VALUES = 100;
	/**
	 * The most terms a filter of {@value #QUERY} takes: more than a list has filterable columns in practice, and at most
	 * 2,000 bind parameters with {@value #MAX_IN_VALUES}-value {@code in} terms, under SQL Server's 2,100.
	 */
	public static final int MAX_FILTER_TERMS = 20;
	/**
	 * The most terms a sort of {@value #QUERY} takes: a further key seldom changes the order, and each adds an
	 * ordering, and perhaps a join, to the statement.
	 */
	public static final int MAX_SORT_TERMS = 5;
	/** The most hits {@value #SEARCH_METADATA} answers. */
	public static final int MAX_SEARCH_LIMIT = 50;
	/** The hits {@value #SEARCH_METADATA} answers when the call does not say. */
	public static final int DEFAULT_SEARCH_LIMIT = 20;
	/** The shortest text {@value #SEARCH_METADATA} searches for. */
	public static final int MIN_SEARCH_TEXT = 2;
	/** The longest text {@value #SEARCH_METADATA} searches for. */
	public static final int MAX_SEARCH_TEXT = 100;
	/** The most bindings one {@value #SET} sets. */
	public static final int MAX_SET_VALUES = 50;
	/** The most members one membership is set to by one {@value #SET}. */
	public static final int MAX_MEMBERS = 500;
	/** The most rows a page of {@value #FIND} answers. */
	public static final int MAX_FIND_LIMIT = 50;
	/** The rows a page of {@value #FIND} answers when the call does not say. */
	public static final int DEFAULT_FIND_LIMIT = 20;
	/** The most rows of each grid an observation shows. */
	public static final int MAX_GRID_ROWS = 50;
	/** The most rows a page of {@value #ROWS} answers. */
	public static final int MAX_ROWS_LIMIT = 200;
	/** The rows a page of {@value #ROWS} answers when the call does not say. */
	public static final int DEFAULT_ROWS_LIMIT = MAX_GRID_ROWS;

	/** The result field {@value}: a drafted task's XML. */
	public static final String XML_KEY = "xml";
	/** The result field {@value}: the decisions a draft leaves to the agent and the person. */
	public static final String DECISIONS_KEY = "decisions";
	/** The result field {@value}: the steps a draft could not carry, each written in it as an {@code <unresolved>}. */
	public static final String UNRESOLVED_KEY = "unresolved";
	/** The result field {@value}: why a step could not be carried. */
	public static final String REASON_KEY = "reason";
	/** The result field {@value}: the sequence numbers of the session log's calls a decision rests on. */
	public static final String CALLS_KEY = "calls";

	/**
	 * Not instantiated: constants only.
	 */
	private AgentToolNames() {
		// constants only
	}
}
