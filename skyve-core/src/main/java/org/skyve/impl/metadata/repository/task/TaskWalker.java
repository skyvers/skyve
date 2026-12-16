package org.skyve.impl.metadata.repository.task;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.BiPredicate;
import java.util.function.Supplier;
import java.util.regex.Pattern;

import org.skyve.domain.messages.DomainException;
import org.skyve.impl.bind.RefusedExpressionException;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The task validator's one walk over a task's statements: it interprets the steps to track the conversations and the
 * current document through {@code new}, {@code open}, {@code zoomIn}, {@code add}, {@code zoomOut}, {@code ok},
 * {@code cancel}, {@code delete}, {@code forEach} and {@code if}, as the conversation engine moves them; it checks each
 * statement against the current document (bindings, actions, expressions with their types, variables) and against the
 * widgets of its agent view, as the engine refuses a binding no widget offers on every run (D-C), with a view's
 * confirmation text confirmed in a file task with {@code confirm="none"}; and it scans what the steps can reach: the
 * derived effect, the view confirm texts and the holds (P10).
 *
 * <p>An {@code if}'s branches start from the same state; where they end on different documents, the walk reports
 * {@link TaskProblem#BRANCHES} rather than guess which one later statements are on, and goes on from the first branch
 * that does not end in {@code fail}. A {@code forEach}'s body must end on the document it started on, as it may run
 * any number of times. A document that did not resolve leaves the statements after it unchecked against it, so that one
 * mistake is reported once. {@code onFailure} starts where a step failed, which the walk cannot know: its statements are
 * checked against the documents they open themselves.
 *
 * <p>Threading: not thread-safe; one instance per walk.
 */
final class TaskWalker implements TaskStatementVisitor {
	/** The variables {@code onFailure} defines, each a {@link String}. */
	static final List<String> FAILURE_VARIABLES = List.of("failedStep", "failureCode", "failureMessage");
	/** A UUID, the shape of a bizId, anywhere in a literal (P18). */
	private static final Pattern UUID = Pattern.compile("[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}");
	/** The engine's confirmation text of a delete when the view gives none ({@code ConversationEngine}). */
	private static final String DELETE_CONFIRMATION_KEY = "ui.delete.confirmation";
	/** The built-in actions that confirm, by name. */
	private static final String SAVE = "Save";
	/** The OK action's name. */
	private static final String OK = "OK";
	/** The Delete action's name. */
	private static final String DELETE = "Delete";
	/** The name of a delete's hold where the record is not known ({@code onFailure} before a {@code new} or {@code open}). */
	static final String UNKNOWN_RECORD = "the record open when the steps failed";
	/** The message of an {@code ask} an {@code onFailure} reaches. */
	private static final String ON_FAILURE_ASKS = "An onFailure cannot ask: nothing waits inside one";
	/** The message of a stored task's value that holds a bizId (P18). */
	private static final String STORED_BIZ_ID = "A stored task may not hold a bizId, or anything shaped like one";
	/** A problem path's suffix for a statement's {@code binding} attribute. */
	private static final String AT_BINDING = "@binding";
	/** A problem path's suffix for a statement's {@code variable} attribute. */
	private static final String AT_VARIABLE = "@variable";
	/** A problem path's suffix for a statement's {@code expression} attribute. */
	private static final String AT_EXPRESSION = "@expression";
	/** A problem path's suffix for a statement's {@code name} attribute. */
	private static final String AT_NAME = "@name";
	/** A problem path's suffix for a statement's {@code input} attribute. */
	private static final String AT_INPUT = "@input";
	/** A problem path's suffix for a statement's {@code row} attribute. */
	private static final String AT_ROW = "@row";
	/** A problem path's suffix for a statement's {@code task} attribute. */
	private static final String AT_TASK = "@task";
	/** A problem path's suffix for an {@code ask}'s or a {@code fail}'s {@code message} attribute. */
	private static final String AT_MESSAGE = "@message";
	/** The words between a value and its type in a type problem's message. */
	private static final String IS_A = " is a ";
	/** The {@code add} statement's element name. */
	private static final String ADD = "add";
	/** The name of a statement's {@code binding} attribute. */
	private static final String BINDING = "binding";
	/** The name of a statement's {@code variable} attribute. */
	private static final String VARIABLE = "variable";
	/** The words between what cannot be read and why, in a problem's message. */
	private static final String CANNOT_BE_READ = " cannot be read: ";
	/** The words between a widget's binding and the action its handler runs, in a problem's message. */
	private static final String HANDLER_RUNS = "'s handler runs ";
	/** Whether the agent view has a lookup or a {@code zoomIn} widget for an association, which a {@code zoomIn} uses. */
	private static final BiPredicate<AgentViewWidgets, String> ZOOMS_ASSOCIATION = (widgets, binding) -> widgets.isLookup(binding) || widgets.isZoomIn(binding);

	/**
	 * A frame of a conversation: a record, or a row or association zoomed into.
	 *
	 * @param document the frame's document, or {@code null} when it did not resolve (or is not known, in
	 * 			{@code onFailure})
	 * @param persisted {@code false} for a record that a {@code new} or {@code add} made and nothing saved yet
	 * @param created {@code true} for a record that a {@code new} or {@code add} made, saved or not: its save creates it
	 * 			(M10), as the effect goes by how the record was opened, not by how many saves it took
	 */
	private record Frame(@Nullable Document document, boolean persisted, boolean created) {
		// a value
	}

	/**
	 * What a grid statement's binding resolves to: an attribute of the document, or else the document a list grid of
	 * its view lists.
	 *
	 * @param target the attribute's target, or {@code null} when the binding is not an attribute
	 * @param listed the list grid's document, or {@code null} when the binding is an attribute, or is neither (reported)
	 */
	private record Resolved(@Nullable TaskBindings.Target target, @Nullable Document listed) {
		// a value
	}

	/**
	 * What the walk knows at a point of the steps.
	 */
	private static final class State {
		/** The open conversations, the current last; each a stack of frames, the record first. */
		private final List<List<Frame>> conversations = new ArrayList<>();
		/** The inputs and variables defined here, with their types. */
		private final Map<String, Class<?>> variables = new LinkedHashMap<>();
		/** Whether where the steps are is not known ({@code onFailure}), so that no statement needs a record here. */
		private boolean unknown;
		/** Whether a {@code fail} ended this path. */
		private boolean ended;

		/**
		 * Returns a copy of this state, for a branch.
		 *
		 * @return the copy; never {@code null}
		 */
		@Nonnull State copy() {
			State result = new State();
			for (List<Frame> conversation : conversations) {
				result.conversations.add(new ArrayList<>(conversation));
			}
			result.variables.putAll(variables);
			result.unknown = unknown;
			result.ended = ended;
			return result;
		}

		/**
		 * Describes where the steps are: the documents of the open conversations and their frames.
		 *
		 * @return the description, such as {@code kitchensink.AgentFixture > kitchensink.AgentFixtureCategory}; never
		 * 			{@code null}
		 */
		@Nonnull String where() {
			StringBuilder result = new StringBuilder(64);
			for (List<Frame> conversation : conversations) {
				if (! result.isEmpty()) {
					result.append(" | ");
				}
				boolean first = true;
				for (Frame frame : conversation) {
					if (! first) {
						result.append(" > ");
					}
					first = false;
					Document document = frame.document();
					result.append((document == null) ? "?" : TaskBindings.qualifiedName(document));
				}
			}
			return result.isEmpty() ? "no record" : result.toString();
		}
	}

	/** The customer whose metadata the task is checked against. */
	private final @Nonnull Customer customer;
	/** The task's module. */
	private final @Nonnull Module module;
	/** Where the task is kept, which sets P18's rules. */
	private final @Nonnull TaskStore store;
	/** Whether to read the agent policy of Java actions, which instantiates them. */
	private final boolean javaActions;
	/** Whether the task has {@code confirm="human"}, so that a person answers a view's confirmation texts. */
	private final boolean human;
	/** The keys ({@code <module>.<Name>}) of the tasks being walked, the outermost first, this task last. */
	private final @Nonnull List<String> chain;
	/** The problems found; for a nested walk (a callee's scan), not reported. */
	private final @Nonnull List<TaskProblem> problems = new ArrayList<>();
	/** The variables a {@code get}, {@code find} or {@code call} assigns anywhere in the steps. */
	private final @Nonnull Set<String> assigned = new HashSet<>();
	/** The call chains, from this task, that come back to a task already in {@link #chain}. */
	private final @Nonnull List<List<String>> cycles = new ArrayList<>();
	/** The call chains, from this task, that nest deeper than the limit. */
	private final @Nonnull List<List<String>> tooDeep = new ArrayList<>();
	/** The views for the agent UX/UI read so far, by document and view name. */
	private final @Nonnull Map<String, AgentViewWidgets> views = new HashMap<>();
	/** The derived effect so far. */
	private @Nonnull TaskEffect effect = TaskEffect.reads;
	/** The view confirm texts met so far, in order. */
	private final @Nonnull Set<String> confirms = new LinkedHashSet<>();
	/** The holds met so far, in order. */
	private final @Nonnull Set<TaskHold> holds = new LinkedHashSet<>();
	/** Whether everything the steps reach was scanned: {@code false} once a {@code call} reaches a Java task. */
	private boolean scanned = true;
	/** Whether a statement reached so far makes a view's handlers run a server action, whatever its policy. */
	private boolean handlerActions = false;
	/** Whether the walk is in the task's {@code onFailure}, where nothing waits. */
	private boolean cleanup = false;
	/** Whether the task's steps, or a task they call, ask ({@code ask}), which an {@code onFailure} may not reach. */
	private boolean asks = false;
	/** Whether the steps make a record ({@code new}, {@code add}), which a save where the place is not known may create. */
	private boolean createsRecords = false;
	/** Where the walk is. */
	private @Nonnull State state = new State();
	/** The path of the statement being visited, such as {@code steps[2].set}. */
	private @Nonnull String here = "";

	/**
	 * Creates a walk.
	 *
	 * @param customer the customer whose metadata the task is checked against; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param store where the task is kept; never {@code null}
	 * @param javaActions whether to read the agent policy of Java actions
	 * @param human whether the task has {@code confirm="human"}
	 * @param chain the keys of the tasks being walked, this task last; never {@code null}
	 */
	TaskWalker(@Nonnull Customer customer,
				@Nonnull Module module,
				@Nonnull TaskStore store,
				boolean javaActions,
				boolean human,
				@Nonnull List<String> chain) {
		this.customer = customer;
		this.module = module;
		this.store = store;
		this.javaActions = javaActions;
		this.human = human;
		this.chain = chain;
	}

	/**
	 * Walks a task: its steps from no record with its inputs defined, then its {@code onFailure} from an unknown place
	 * with the inputs and the failure variables defined.
	 *
	 * @param inputs the inputs' names and types; never {@code null}
	 * @param steps the steps, or {@code null} for none
	 * @param onFailure the {@code onFailure} statements, or {@code null} for none
	 */
	void walk(@Nonnull Map<String, Class<?>> inputs, @Nullable TaskStatements steps, @Nullable TaskStatements onFailure) {
		if (steps != null) {
			state = new State();
			state.variables.putAll(inputs);
			walk("steps", steps.getStatements());
		}
		if (onFailure != null) {
			state = new State();
			state.unknown = true;
			state.variables.putAll(inputs);
			for (String name : FAILURE_VARIABLES) {
				state.variables.put(name, String.class);
			}
			cleanup = true;
			try {
				walk("onFailure", onFailure.getStatements());
			}
			finally {
				cleanup = false;
			}
		}
	}

	/**
	 * Returns the problems found.
	 *
	 * @return the problems, in the order met; never {@code null}
	 */
	@Nonnull List<TaskProblem> problems() {
		return problems;
	}

	/**
	 * Returns whether a {@code get}, {@code find} or {@code call} assigns a variable anywhere in the steps.
	 *
	 * @param name the variable's name; never {@code null}
	 * @return {@code true} if a statement assigns it
	 */
	boolean assigns(@Nonnull String name) {
		return assigned.contains(name);
	}

	/**
	 * Returns what the walk scanned.
	 *
	 * @return the derived effect, the confirm texts and the holds; never {@code null}
	 */
	@Nonnull TaskScan scan() {
		return new TaskScan(effect, List.copyOf(confirms), List.copyOf(holds), scanned, handlerActions);
	}

	/**
	 * Walks a list of statements.
	 *
	 * @param path the list's path, such as {@code steps} or {@code steps[1].if.then}; never {@code null}
	 * @param statements the statements; never {@code null}
	 */
	private void walk(@Nonnull String path, @Nonnull List<TaskStatement> statements) {
		String outer = here;
		int i = 0;
		for (TaskStatement statement : statements) {
			here = path + '[' + i++ + ']';
			statement.accept(this);
		}
		here = outer;
	}

	// ======== the statements ========

	/**
	 * Opens a new record of a document in a new conversation.
	 */
	@Override
	public void visit(@Nonnull TaskNewStatement statement) {
		String at = at("new");
		String documentName = required(at, "document", statement::getDocument);
		Document document = (documentName == null) ? null : document(at, statement.getModule(), documentName);
		open(document, false);
	}

	/**
	 * Opens a record of a document by its bizId in a new conversation.
	 */
	@Override
	public void visit(@Nonnull TaskOpenStatement statement) {
		String at = at("open");
		String documentName = required(at, "document", statement::getDocument);
		Document document = (documentName == null) ? null : document(at, statement.getModule(), documentName);
		String bizId = required(at, "bizId", statement::getBizId);
		if (bizId != null) {
			refuseLiteralBizId(at + "@bizId", bizId);
			expectType(at + "@bizId", bizId, null, String.class);
		}
		open(document, true);
	}

	/**
	 * Zooms into a row of a grid, a record of a list grid, or an association.
	 */
	@Override
	public void visit(@Nonnull TaskZoomInStatement statement) {
		String at = at("zoomIn");
		String row = statement.getRow();
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		String binding = required(at, BINDING, statement::getBinding);
		if (binding == null) {
			pushUnknown(frame);
			return;
		}
		if (row != null) {
			refuseLiteralBizId(at + AT_ROW, row);
			expectType(at + AT_ROW, row, document, String.class);
		}
		if ((frame == null) || (document == null)) {
			handlersUnknown();
			pushUnknown(frame);
			return;
		}
		handlers(at, document, frame, binding, false);
		Resolved resolved = resolveOrListGrid(at + AT_BINDING, document, frame, binding);
		TaskBindings.Target target = resolved.target();
		Document listed = resolved.listed();
		if (target != null) {
			AttributeType type = target.type();
			if (isRelation(type)) {
				boolean grid = isCollection(type);
				zoomInRow(at, binding, grid, row);
				onView(at, document, frame, binding, "zoomIn", grid ? AgentViewWidgets::isDataGrid : ZOOMS_ASSOCIATION);
				push(new Frame(TaskBindings.related(customer, target), true, false));
			}
			else {
				problem(at + AT_BINDING, TaskProblem.BINDING, binding + " of " + TaskBindings.qualifiedName(document) + " is not an association or a collection to zoom into");
				push(new Frame(null, true, false));
			}
		}
		else if (listed != null) {
			zoomInRow(at, binding, true, row);
			open(listed, true);
		}
		else {
			push(new Frame(null, true, false));
		}
	}

	/**
	 * Checks a {@code zoomIn}'s row as the engine takes it: a grid (a collection or a list grid) is zoomed into at a
	 * row, an association without one.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param grid {@code true} for a collection or a list grid, {@code false} for an association
	 * @param row the row, or {@code null}
	 */
	private void zoomInRow(@Nonnull String at, @Nonnull String binding, boolean grid, @Nullable String row) {
		if (grid && (row == null)) {
			problem(at + AT_ROW, TaskProblem.BINDING, binding + " is a grid: a zoomIn names the row to zoom into");
		}
		else if ((! grid) && (row != null)) {
			problem(at + AT_ROW, TaskProblem.BINDING, binding + " is an association: a zoomIn into it names no row");
		}
	}

	/**
	 * Zooms out of the row or association zoomed into. The view handlers a {@code zoomOut} runs are counted at the
	 * {@code zoomIn} or {@code add} that opened the frame; at the unknown place, where that frame is not known, they
	 * may be any.
	 */
	@Override
	public void visit(@Nonnull TaskZoomOutStatement statement) {
		String at = at("zoomOut");
		if (state.unknown) {
			handlersUnknown();
			return;
		}
		List<Frame> conversation = conversation(at);
		if (conversation == null) {
			return;
		}
		if (conversation.size() < 2) {
			problem(at, TaskProblem.ZOOM_OUT, "Nothing is zoomed into here: the steps are at the record of " + state.where());
		}
		else {
			conversation.remove(conversation.size() - 1);
		}
	}

	/**
	 * Saves the record and ends its conversation.
	 */
	@Override
	public void visit(@Nonnull TaskOkStatement statement) {
		String at = at("ok");
		Boolean confirmed = statement.getConfirmed();
		refuseConfirmed(at, confirmed);
		Frame top = recordFrame(at, OK);
		if (top != null) {
			commit(top);
			confirm(at, top, OK, confirmed);
		}
		else if (state.unknown) {
			commitUnknown();
		}
		close();
	}

	/**
	 * Ends the conversation without saving.
	 */
	@Override
	public void visit(@Nonnull TaskCancelStatement statement) {
		String at = at("cancel");
		if (! state.unknown) {
			conversation(at);
		}
		close();
	}

	/**
	 * Saves the record; the conversation goes on.
	 */
	@Override
	public void visit(@Nonnull TaskSaveStatement statement) {
		String at = at("save");
		Boolean confirmed = statement.getConfirmed();
		refuseConfirmed(at, confirmed);
		Frame top = recordFrame(at, SAVE);
		if (top == null) {
			if (state.unknown) {
				commitUnknown();
			}
		}
		else {
			commit(top);
			confirm(at, top, SAVE, confirmed);
			List<Frame> conversation = state.conversations.get(state.conversations.size() - 1);
			conversation.set(0, new Frame(top.document(), true, top.created()));
		}
	}

	/**
	 * Deletes the record and ends its conversation: always a hold for the person (decision 69).
	 */
	@Override
	public void visit(@Nonnull TaskDeleteStatement statement) {
		String at = at("delete");
		refuseConfirmed(at, statement.getConfirmed());
		Frame top = recordFrame(at, DELETE);
		if (top != null) {
			raise(TaskEffect.deletes);
			Document document = top.document();
			if (document != null) {
				holds.add(new TaskHold(TaskHold.Kind.delete, TaskBindings.qualifiedName(document)));
				AgentViewWidgets widgets = widgets(at, document, top);
				Action action = (widgets == null) ? null : widgets.implicitAction(DELETE);
				String text = confirmation(action);
				confirms.add((text == null) ?
								OWASP.messageText(Util.nullSafeI18n(DELETE_CONFIRMATION_KEY, document.getLocalisedSingularAlias())) :
								text);
			}
		}
		else if (state.unknown) {
			// the place the walk does not know (onFailure) may be at a record, so the delete counts there
			raise(TaskEffect.deletes);
			holds.add(new TaskHold(TaskHold.Kind.delete, UNKNOWN_RECORD));
		}
		close();
	}

	/**
	 * Adds a row to a data grid (zoomed into unless the grid is inline), a record from a list grid (in a conversation of
	 * its own), or a new record for a lookup (zoomed into).
	 */
	@Override
	public void visit(@Nonnull TaskAddStatement statement) {
		String at = at(ADD);
		String binding = required(at, BINDING, statement::getBinding);
		String variable = statement.getVariable();
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		if ((binding != null) && (frame != null) && (document != null)) {
			handlers(at, document, frame, binding, false);
			add(at, document, frame, binding);
		}
		else {
			if ((frame == null) || (document == null)) {
				handlersUnknown();
			}
			pushUnknown(frame);
		}
		if (variable != null) {
			define(at + AT_VARIABLE, variable, String.class);
		}
	}

	/**
	 * Removes a row of a data grid.
	 */
	@Override
	public void visit(@Nonnull TaskRemoveStatement statement) {
		String at = at("remove");
		String binding = required(at, BINDING, statement::getBinding);
		// the schema requires the row, as the engine does, but a task built in code can lack it
		String row = required(at, "row", statement::getRow);
		if ((binding != null) && (row != null)) {
			grid(at, binding, row, true);
		}
	}

	/**
	 * Selects a row of a grid, or clears the selection.
	 */
	@Override
	public void visit(@Nonnull TaskSelectStatement statement) {
		String at = at("select");
		String binding = required(at, BINDING, statement::getBinding);
		if (binding != null) {
			grid(at, binding, statement.getRow(), false);
		}
	}

	/**
	 * Sets a field, or an inline grid's cell, to an expression's value, typed by the field's attribute.
	 */
	@Override
	public void visit(@Nonnull TaskSetStatement statement) {
		String at = at("set");
		String binding = required(at, BINDING, statement::getBinding);
		String expression = required(at, "expression", statement::getExpression);
		if ((binding == null) || (expression == null)) {
			return;
		}
		String grid = statement.getGrid();
		String row = statement.getRow();
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		Class<?> type = typeOrReport(at + AT_EXPRESSION, expression, document);
		if (row != null) {
			refuseLiteralBizId(at + AT_ROW, row);
			expectType(at + AT_ROW, row, document, String.class);
		}
		if ((frame == null) || (document == null)) {
			handlersUnknown();
			return;
		}
		if (grid == null) {
			handlers(at, document, frame, binding, false);
		}
		else {
			// a cell runs its grid's handlers and its column widget's, as the engine sets it through the cell's field
			handlers(at, document, frame, grid, false);
			handlers(at, document, frame, AgentViewWidgets.cellSource(grid, binding), grid + " column " + binding, false);
		}
		Document target = setTarget(at, document, grid, row);
		if (target == null) {
			return;
		}
		AttributeType attributeType = settable(at + AT_BINDING, target, binding);
		if (attributeType == null) {
			return;
		}
		settableOnView(at, document, frame, grid, binding);
		setType(at, binding, expression, type, attributeType);
		if ((attributeType == AttributeType.association) && isStored() && (expression.indexOf('{') < 0)) {
			storedBizId(at + AT_EXPRESSION, "A stored task may not name a record by a literal bizId");
		}
	}

	/**
	 * Checks that a {@code set}'s expression is of a type its field takes. A plain literal (no {@code {el:}}) for a
	 * decimal, temporal or geometry field is sent as it is, and the engine converts it by the field's type, so it must
	 * read as the runner reads it (D-D, {@link TaskLiterals}).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param binding the field's binding; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @param type the expression's type, or {@code null} when it is not known (reported)
	 * @param attributeType the field's type; never {@code null}
	 */
	private void setType(@Nonnull String at, @Nonnull String binding, @Nonnull String expression, @Nullable Class<?> type, @Nonnull AttributeType attributeType) {
		boolean plain = (type == String.class) && (expression.indexOf('{') < 0);
		valueType(at + AT_EXPRESSION, binding, expression, type, plain, attributeType);
	}

	/**
	 * Checks that a value is of a type a field takes: a plain literal for a decimal, temporal or geometry field must
	 * read as the engine reads it when it converts the literal by the field's type ({@link TaskLiterals}), and any other
	 * value's type must be one the field takes.
	 *
	 * @param at the value's path; never {@code null}
	 * @param binding the field's binding, or a list's column; never {@code null}
	 * @param value the expression, or the plain literal; never {@code null}
	 * @param type the value's type, or {@code null} when it is not known (reported), which is not checked
	 * @param plain whether the value is a plain literal, which is text
	 * @param attributeType the field's type; never {@code null}
	 */
	private void valueType(@Nonnull String at,
							@Nonnull String binding,
							@Nonnull String value,
							@Nullable Class<?> type,
							boolean plain,
							@Nonnull AttributeType attributeType) {
		if (plain && TaskLiterals.converts(attributeType)) {
			if (TaskLiterals.decode(attributeType, value) == null) {
				problem(at, TaskProblem.TYPE, value + " is not a literal " + attributeType + " (" + TaskLiterals.FORMATS + ')');
			}
		}
		else if ((type != null) && (! TaskTypes.accepts(attributeType, type))) {
			problem(at, TaskProblem.TYPE, value + IS_A + type.getSimpleName() + ", which " + binding + " (" + attributeType + ") cannot take");
		}
	}

	/**
	 * Returns the document a {@code set} sets a field of: the current one, or an inline grid's element for a cell, which
	 * needs its row (and a row needs its grid).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param grid the inline grid's binding, or {@code null} for a field of the current document
	 * @param row the cell's row, or {@code null}
	 * @return the document, or {@code null} (reported) when the grid does not resolve
	 */
	private @Nullable Document setTarget(@Nonnull String at, @Nonnull Document document, @Nullable String grid, @Nullable String row) {
		if (grid == null) {
			if (row != null) {
				problem(at + AT_ROW, TaskProblem.BINDING, "A row is only for an inline grid's cell: name its grid too");
			}
			return document;
		}
		if (row == null) {
			problem(at + AT_ROW, TaskProblem.BINDING, "An inline grid's cell needs the row it is in");
		}
		return element(at + "@grid", document, grid);
	}

	/**
	 * Reads a field into a variable.
	 */
	@Override
	public void visit(@Nonnull TaskGetStatement statement) {
		String at = at("get");
		String binding = required(at, BINDING, statement::getBinding);
		String variable = required(at, VARIABLE, statement::getVariable);
		Frame frame = current(at);
		Class<?> type = Object.class;
		Document document = (frame == null) ? null : frame.document();
		if ((binding != null) && (frame != null) && (document != null)) {
			TaskBindings.Target target = resolveOrReport(at + AT_BINDING, document, binding);
			if (target != null) {
				type = TaskTypes.variableType(target);
				onView(at, document, frame, binding, "get", (widgets, shown) -> widgets.isField(shown) || widgets.isDisplay(shown));
			}
		}
		if (variable != null) {
			assigned.add(variable);
			define(at + AT_VARIABLE, variable, type);
		}
	}

	/**
	 * Finds one record by a lookup's search, or by a list's filter, into a variable holding its bizId.
	 */
	@Override
	public void visit(@Nonnull TaskFindStatement statement) {
		String at = at("find");
		String binding = statement.getBinding();
		String search = statement.getSearch();
		String documentName = statement.getDocument();
		String queryName = statement.getQuery();
		String moduleName = statement.getModule();
		List<TaskWhere> where = statement.getWhere();
		boolean list = (binding == null) && (search == null) && ((documentName == null) != (queryName == null));
		if ((binding != null) && (search != null) && (documentName == null) && (queryName == null) && (moduleName == null) && where.isEmpty()) {
			findByLookup(at, binding, search);
		}
		else if (list) {
			findInList(at, moduleName, documentName, queryName, where);
		}
		else {
			problem(at, TaskProblem.FIND, "A find is a lookup (binding and search) or a list (one of document and query, with module and where)");
		}
		String variable = required(at, VARIABLE, statement::getVariable);
		if (variable != null) {
			assigned.add(variable);
			define(at + AT_VARIABLE, variable, String.class);
		}
	}

	/**
	 * Waits for a choice among labelled options, into a variable holding the chosen code: at least one option, each
	 * code given once (an answer names its option by the code); the message is typed as an expression, as a
	 * {@code fail}'s is; a stored task's code shaped like a bizId is reported (P18). Its title and each label are at
	 * most {@value TaskValidator#MAX_ASK_LABEL} characters and its message {@value TaskValidator#MAX_ASK_MESSAGE}, as
	 * they are shown to the person and to the agent as they are. Never in an {@code onFailure}, where nothing waits.
	 */
	@Override
	public void visit(@Nonnull TaskAskStatement statement) {
		String at = at("ask");
		if (cleanup) {
			problem(at, TaskProblem.ASK, ON_FAILURE_ASKS);
		}
		else {
			asks = true;
		}
		String text = required(at, "message", statement::getMessage);
		if (text != null) {
			String messageAt = at + AT_MESSAGE;
			typeOrReport(messageAt, text, currentDocument());
			tooLong(messageAt, text, TaskValidator.MAX_ASK_MESSAGE);
		}
		String title = statement.getTitle();
		if (title != null) {
			tooLong(at + "@title", title, TaskValidator.MAX_ASK_LABEL);
		}
		options(at, statement.getOptions());
		String variable = required(at, VARIABLE, statement::getVariable);
		if (variable != null) {
			assigned.add(variable);
			define(at + AT_VARIABLE, variable, String.class);
		}
	}

	/**
	 * Checks an {@code ask}'s options: at least one, each with a code and a label, each code given once, each label
	 * at most {@value TaskValidator#MAX_ASK_LABEL} characters, and a stored task's code not shaped like a bizId (P18).
	 *
	 * @param at the ask's path; never {@code null}
	 * @param options the options; never {@code null}
	 */
	private void options(@Nonnull String at, @Nonnull List<TaskAskOption> options) {
		if (options.isEmpty()) {
			problem(at, TaskProblem.ASK, "An ask needs at least one option");
		}
		Set<String> codes = new HashSet<>();
		for (int i = 0, l = options.size(); i < l; i++) {
			TaskAskOption option = options.get(i);
			String optionPath = at + ".option[" + i + ']';
			String code = required(optionPath, "code", option::getCode);
			String label = required(optionPath, "label", option::getLabel);
			if (label != null) {
				tooLong(optionPath + "@label", label, TaskValidator.MAX_ASK_LABEL);
			}
			if (code != null) {
				String optionAt = optionPath + "@code";
				if (! codes.add(code)) {
					problem(optionAt, TaskProblem.ASK, "The option code " + code + " is given twice: an answer names its option by its code");
				}
				if (isStored() && UUID.matcher(code).find()) {
					storedBizId(optionAt, STORED_BIZ_ID);
				}
			}
		}
	}

	/**
	 * Reports an {@code ask}'s text longer than its cap.
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param text the text; never {@code null}
	 * @param most the most characters it may have
	 */
	private void tooLong(@Nonnull String at, @Nonnull String text, int most) {
		int length = text.length();
		if (length > most) {
			problem(at, TaskProblem.ASK, "The text has " + length + " characters, more than the " + most + " an ask shows");
		}
	}

	/**
	 * Runs an action of the current document: at least {@code updates}, and a hold and {@code external} when its agent
	 * policy is {@code human}; refused at validation when it is {@code never}.
	 */
	@Override
	public void visit(@Nonnull TaskActionStatement statement) {
		String at = at("action");
		Boolean confirmed = statement.getConfirmed();
		refuseConfirmed(at, confirmed);
		Frame frame = current(at);
		raise(TaskEffect.updates);
		Document document = (frame == null) ? null : frame.document();
		String name = required(at, "name", statement::getName);
		if ((name == null) || (frame == null) || (document == null)) {
			return;
		}
		ProvidedRepository repository = repository();
		ActionMetaData metaDataAction;
		try {
			metaDataAction = repository.getMetaDataAction(customer, document, name);
		}
		catch (MetaDataException e) {
			problem(at + AT_NAME, TaskProblem.ACTION, name + " of " + TaskBindings.qualifiedName(document) + CANNOT_BE_READ + message(e));
			return;
		}
		if ((metaDataAction == null) && (repository.getJavaClass(customer, actionKey(document, name)) == null)) {
			problem(at + AT_NAME, TaskProblem.ACTION, TaskBindings.qualifiedName(document) + " has no action " + name);
			return;
		}
		AgentPolicy policy = policy(document, name, metaDataAction);
		if (policy == AgentPolicy.never) {
			problem(at + AT_NAME, TaskProblem.ACTION, name + " has agent policy never: an agent may never run it");
		}
		AgentViewWidgets widgets = widgets(at, document, frame);
		Action action = (widgets == null) ? null : widgets.customAction(name);
		if ((widgets != null) && (action == null)) {
			problem(at + AT_NAME, TaskProblem.ACTION, "The agent view of " + TaskBindings.qualifiedName(document) + " does not offer " + name + ", so an agent cannot run it");
		}
		confirmText(at, confirmation(action), confirmed);
	}

	/**
	 * Walks both branches from the same state, and joins them.
	 */
	@Override
	public void visit(@Nonnull TaskIfStatement statement) {
		String at = at("if");
		String condition = required(at, "condition", statement::getCondition);
		Class<?> type = (condition == null) ? null : typeOrReport(at + "@condition", condition, currentDocument());
		if ((type != null) && (type != Object.class) && (type != Boolean.class)) {
			problem(at + "@condition", TaskProblem.TYPE, condition + IS_A + type.getSimpleName() + ", not a boolean");
		}
		State entry = state;
		state = entry.copy();
		TaskStatements thenStatements = required(at, "then", statement::getThen);
		if (thenStatements != null) {
			walk(at + ".then", thenStatements.getStatements());
		}
		State then = state;
		state = entry.copy();
		TaskStatements otherwise = statement.getElse();
		if (otherwise != null) {
			walk(at + ".else", otherwise.getStatements());
		}
		state = join(at, then, state);
	}

	/**
	 * Walks the body once, with the item variable defined, and checks that it ends where it started.
	 */
	@Override
	public void visit(@Nonnull TaskForEachStatement statement) {
		String at = at("forEach");
		String input = statement.getInput();
		String variable = statement.getVariable();
		String binding = statement.getBinding();
		Integer max = statement.getMax();
		int sources = ((input == null) ? 0 : 1) + ((variable == null) ? 0 : 1) + ((binding == null) ? 0 : 1);
		Class<?> itemType = Object.class;
		if (sources == 1) {
			itemType = forEachSource(at, input, variable, binding);
		}
		else {
			problem(at, TaskProblem.FOR_EACH, "A forEach names exactly one of input, variable and binding, not " + sources);
		}
		if ((max != null) && (max.intValue() < 1)) {
			problem(at + "@max", TaskProblem.FOR_EACH, "max must be at least 1, not " + max);
		}
		State entry = state;
		state = entry.copy();
		String item = statement.getVar();
		if (item != null) {
			define(at + "@var", item, itemType);
		}
		walk(at, statement.getStatements());
		State body = state;
		if (! body.ended) {
			String entryWhere = entry.where();
			String bodyWhere = body.where();
			if (! bodyWhere.equals(entryWhere)) {
				problem(at, TaskProblem.BRANCHES, "The body starts at " + entryWhere + " but ends at " + bodyWhere + ": it must end where it starts, as it may run any number of times");
			}
		}
		state = entry;
	}

	/**
	 * Calls another task: its inputs from {@code with}, its outputs into variables; its scan is this task's too.
	 */
	@Override
	public void visit(@Nonnull TaskCallStatement statement) {
		String at = at("call");
		String task = required(at, "task", statement::getTask);
		Callee callee = (task == null) ? null : callee(at, task);
		callWith(at, statement.getWith(), callee);
		callResults(at, statement.getResults(), callee);
		if (callee != null) {
			callScan(at, callee);
		}
	}

	/**
	 * Checks a call's {@code with}: each input given once, known to the callee and of a type it takes, and every
	 * required input given.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param with the arguments; never {@code null}
	 * @param callee the callee, or {@code null} when it did not resolve
	 */
	private void callWith(@Nonnull String at, @Nonnull List<TaskCallWith> with, @Nullable Callee callee) {
		Map<String, Class<?>> calleeInputs = Map.of();
		List<String> requiredInputs = List.of();
		String key = null;
		if (callee != null) {
			Module calleeModule = callee.module();
			TaskMetaData calleeTask = callee.task();
			calleeInputs = TaskTypes.inputTypes(customer, calleeModule, calleeTask);
			requiredInputs = TaskTypes.requiredInputs(customer, calleeModule, calleeTask);
			key = callee.key();
		}
		Set<String> given = new HashSet<>();
		int i = 0;
		for (TaskCallWith argument : with) {
			String path = at + ".with[" + i++ + ']';
			String input = required(path, "input", argument::getInput);
			String expression = required(path, "expression", argument::getExpression);
			if ((input == null) || (expression == null)) {
				continue;
			}
			Class<?> type = typeOrReport(path + AT_EXPRESSION, expression, currentDocument());
			if (! given.add(input)) {
				problem(path + AT_INPUT, TaskProblem.DUPLICATE, input + " is given twice");
			}
			if (key != null) {
				argument(path, key, calleeInputs.get(input), input, expression, type);
			}
		}
		for (String required : requiredInputs) {
			if (! given.contains(required)) {
				problem(at, TaskProblem.CALL, key + " needs its input " + required + ", which the call does not give");
			}
		}
	}

	/**
	 * Checks one argument of a call against the callee's input.
	 *
	 * @param path the argument's path; never {@code null}
	 * @param key the callee's key; never {@code null}
	 * @param expected the type of the callee's input, or {@code null} if it has no input of that name
	 * @param input the input's name; never {@code null}
	 * @param expression the argument's expression; never {@code null}
	 * @param type the expression's type, or {@code null} when it is not known
	 */
	private void argument(@Nonnull String path,
							@Nonnull String key,
							@Nullable Class<?> expected,
							@Nonnull String input,
							@Nonnull String expression,
							@Nullable Class<?> type) {
		if (expected == null) {
			problem(path + AT_INPUT, TaskProblem.CALL, key + " has no input " + input);
		}
		else if ((type != null) && (! TaskTypes.compatible(expected, type))) {
			problem(path + AT_EXPRESSION, TaskProblem.TYPE, expression + IS_A + type.getSimpleName() + ", which input " + input + " (" + expected.getSimpleName() + ") cannot take");
		}
	}

	/**
	 * Checks a call's {@code results}: each output known to the callee; each variable defined with the output's type.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param results the results; never {@code null}
	 * @param callee the callee, or {@code null} when it did not resolve
	 */
	private void callResults(@Nonnull String at, @Nonnull List<TaskCallResult> results, @Nullable Callee callee) {
		Map<String, Class<?>> calleeOutputs = (callee == null) ? Map.of() : TaskTypes.outputTypes(customer, callee.module(), callee.task());
		String key = (callee == null) ? null : callee.key();
		int i = 0;
		for (TaskCallResult result : results) {
			String path = at + ".results[" + i++ + ']';
			String output = required(path, "output", result::getOutput);
			String variable = required(path, VARIABLE, result::getVariable);
			if ((output == null) || (variable == null)) {
				continue;
			}
			Class<?> type = Object.class;
			if (key != null) {
				Class<?> declared = calleeOutputs.get(output);
				if (declared == null) {
					problem(path + "@output", TaskProblem.CALL, key + " has no output " + output);
				}
				else {
					type = declared;
				}
			}
			assigned.add(variable);
			define(path + AT_VARIABLE, variable, type);
		}
	}

	/**
	 * Ends the run with a message: the path ends here.
	 */
	@Override
	public void visit(@Nonnull TaskFailStatement statement) {
		String at = at("fail");
		String text = required(at, "message", statement::getMessage);
		if (text != null) {
			typeOrReport(at + AT_MESSAGE, text, currentDocument());
		}
		state.ended = true;
	}

	/**
	 * Refuses a draft's {@code <unresolved>} placeholder, in every task: it names a step that never became a statement,
	 * so a task holding one cannot run as its author meant.
	 */
	@Override
	public void visit(@Nonnull TaskUnresolvedStatement statement) {
		problem(at("unresolved"), TaskProblem.UNRESOLVED,
				"A draft's step " + statement.getStep() + " could not become a statement (" + statement.getReason() +
					"): write the statement it stands for, or remove it");
	}

	// ======== the walk's parts ========

	/**
	 * A callee resolved for the customer.
	 *
	 * @param key the callee's key, {@code <module>.<Name>}; never {@code null}
	 * @param module the callee's module; never {@code null}
	 * @param task the callee; never {@code null}
	 */
	private record Callee(@Nonnull String key, @Nonnull Module module, @Nonnull TaskMetaData task) {
		// a value
	}

	/**
	 * Reads a required attribute of a statement, reporting it when a model built in code leaves it out (see
	 * {@link TaskValidator#required}), so that the statement is not checked against a {@code null}.
	 *
	 * @param <T> the attribute's type
	 * @param at the statement's path; never {@code null}
	 * @param attribute the attribute's name; never {@code null}
	 * @param getter the attribute's getter; never {@code null}
	 * @return the attribute's value, or {@code null} (reported) when it is left out
	 */
	private @Nullable <T> T required(@Nonnull String at, @Nonnull String attribute, @Nonnull Supplier<T> getter) {
		return TaskValidator.required(at, attribute, getter, problems);
	}

	/**
	 * The repository the validation reads; always set by the time metadata is validated.
	 *
	 * @return the repository; never {@code null}
	 * @throws NullPointerException if no repository is set
	 */
	private static @Nonnull ProvidedRepository repository() {
		return Objects.requireNonNull(ProvidedRepositoryFactory.get(), "No repository is set");
	}

	/**
	 * Resolves a {@code call}'s callee for the customer: a name in this task's module, or {@code <module>.<Name>}. A
	 * saved task's key ({@value TaskStore#SAVED_PREFIX}) is refused, whatever the caller (P18).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param name the {@code task} attribute; never {@code null}
	 * @return the callee, or {@code null} (reported) if it does not resolve
	 */
	private @Nullable Callee callee(@Nonnull String at, @Nonnull String name) {
		if (name.startsWith(TaskStore.SAVED_PREFIX)) {
			problem(at + AT_TASK,
					TaskProblem.STORED_CALL,
					switch (store) {
						case saved -> "A saved task may not call a saved task (P18): it would be resolved with the caller's visibility, which validation does not have";
						case system -> "An administrator's override may not call a saved task (P18)";
						case file -> "A task file may not call a saved task (P18)";
					});
			return null;
		}
		int dot = name.indexOf('.');
		String moduleName = (dot < 0) ? module.getName() : name.substring(0, dot);
		String taskName = name.substring(dot + 1);
		Module calleeModule = module(at + AT_TASK, moduleName);
		if (calleeModule == null) {
			return null;
		}
		String key = moduleName + '.' + taskName;
		try {
			TaskMetaData task = repository().getTask(customer, calleeModule, taskName);
			if (task == null) {
				problem(at + AT_TASK, TaskProblem.CALL, "There is no task " + key + " for customer " + customer.getName());
				return null;
			}
			return new Callee(key, calleeModule, task);
		}
		catch (MetaDataException e) {
			problem(at + AT_TASK, TaskProblem.CALL, key + CANNOT_BE_READ + message(e));
			return null;
		}
	}

	/**
	 * Adds a callee's scan to this task's, walking it with this chain; a cycle or a chain past the limit is not walked,
	 * and is reported at this statement (by the outermost walk only).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param callee the callee; never {@code null}
	 */
	private void callScan(@Nonnull String at, @Nonnull Callee callee) {
		String key = callee.key();
		List<String> calleeChain = new ArrayList<>(chain);
		calleeChain.add(key);
		List<List<String>> calleeCycles = new ArrayList<>();
		List<List<String>> calleeTooDeep = new ArrayList<>();
		if (chain.contains(key)) {
			calleeCycles.add(calleeChain);
		}
		else if (calleeChain.size() > TaskValidator.MAX_CALL_DEPTH + 1) {
			calleeTooDeep.add(calleeChain);
		}
		else {
			TaskMetaData task = callee.task();
			TaskStatements steps = task.getSteps();
			if (steps == null) {
				raise(task.getEffect());
				scanned = false;
			}
			else {
				Module calleeModule = callee.module();
				TaskWalker walker = new TaskWalker(customer, calleeModule, TaskStore.file, javaActions, task.getConfirm() == TaskConfirm.human, calleeChain);
				walker.walk(TaskTypes.inputTypes(customer, calleeModule, task), steps, task.getOnFailure());
				TaskScan calleeScan = walker.scan();
				raise(calleeScan.effect());
				confirms.addAll(calleeScan.confirms());
				holds.addAll(calleeScan.holds());
				scanned = scanned && calleeScan.scanned();
				handlerActions = handlerActions || calleeScan.handlerActions();
				calleeCycles.addAll(walker.cycles);
				calleeTooDeep.addAll(walker.tooDeep);
				if (walker.asks) {
					calleeAsks(at, key);
				}
			}
		}
		cycles.addAll(calleeCycles);
		tooDeep.addAll(calleeTooDeep);
		if (chain.size() == 1) {
			for (List<String> cycle : calleeCycles) {
				problem(at + AT_TASK, TaskProblem.CALL_CYCLE, "The call comes back to a task already running: " + String.join(" -> ", cycle));
			}
			for (List<String> deep : calleeTooDeep) {
				problem(at + AT_TASK, TaskProblem.CALL_DEPTH, "The calls nest deeper than " + TaskValidator.MAX_CALL_DEPTH + ": " + String.join(" -> ", deep));
			}
		}
	}

	/**
	 * Notes that a called task asks: an {@code ask} of this task's steps would, or one in its {@code onFailure} is
	 * reported at the call.
	 *
	 * @param at the call's path; never {@code null}
	 * @param key the callee's key; never {@code null}
	 */
	private void calleeAsks(@Nonnull String at, @Nonnull String key) {
		if (cleanup) {
			problem(at + AT_TASK, TaskProblem.ASK, key + " asks. " + ON_FAILURE_ASKS);
		}
		else {
			asks = true;
		}
	}

	/**
	 * Checks a lookup {@code find}: the binding is an association of the current document.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param search the search expression; never {@code null}
	 */
	private void findByLookup(@Nonnull String at, @Nonnull String binding, @Nonnull String search) {
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		expectType(at + "@search", search, document, String.class);
		if ((frame == null) || (document == null)) {
			return;
		}
		TaskBindings.Target target = resolveOrReport(at + AT_BINDING, document, binding);
		if (target == null) {
			return;
		}
		AttributeType type = target.type();
		if ((type != AttributeType.association) && (type != AttributeType.inverseOne)) {
			problem(at + AT_BINDING, TaskProblem.FIND, binding + " of " + TaskBindings.qualifiedName(document) + " is not an association to look a record up for");
		}
		else {
			onView(at, document, frame, binding, "find", AgentViewWidgets::isField);
		}
	}

	/**
	 * Checks a list {@code find}: the document or query exists, and each {@code where} names a column of it.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param moduleName the module, or {@code null} for the task's
	 * @param documentName the document, or {@code null} for a query
	 * @param queryName the query, or {@code null} for a document
	 * @param where the filter; never {@code null}
	 */
	private void findInList(@Nonnull String at,
								@Nullable String moduleName,
								@Nullable String documentName,
								@Nullable String queryName,
								@Nonnull List<TaskWhere> where) {
		Document document = null;
		MetaDataQueryDefinition query = null;
		if (documentName != null) {
			document = document(at, moduleName, documentName);
		}
		else if (queryName != null) {
			query = listQuery(at, moduleName, queryName);
		}
		int i = 0;
		for (TaskWhere filter : where) {
			filter(at + ".where[" + i++ + ']', filter, document, query);
		}
	}

	/**
	 * Returns the query a list {@code find} names.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param moduleName the module, or {@code null} for the task's
	 * @param queryName the query; never {@code null}
	 * @return the query, or {@code null} (reported) if the module or the query does not exist
	 */
	private @Nullable MetaDataQueryDefinition listQuery(@Nonnull String at, @Nullable String moduleName, @Nonnull String queryName) {
		Module queryModule = (moduleName == null) ? module : module(at + "@module", moduleName);
		if (queryModule == null) {
			return null;
		}
		MetaDataQueryDefinition result = queryModule.getMetaDataQuery(queryName);
		if (result == null) {
			problem(at + "@query", TaskProblem.FIND, "Module " + queryModule.getName() + " has no query " + queryName);
		}
		return result;
	}

	/**
	 * Checks one {@code where} of a list {@code find}: its column, the count of its values for its operator, and each
	 * value, typed against the column. {@code null} and {@code notNull} take no value, {@code in} takes one or more,
	 * and the other operators take one; a value is the {@code expression} attribute or a {@code <value>}, not both.
	 *
	 * @param path the filter's path; never {@code null}
	 * @param filter the filter; never {@code null}
	 * @param document the listed document, or {@code null} for a query or one that did not resolve
	 * @param query the listed query, or {@code null} for a document or one that did not resolve
	 */
	private void filter(@Nonnull String path,
						@Nonnull TaskWhere filter,
						@Nullable Document document,
						@Nullable MetaDataQueryDefinition query) {
		String column = required(path, "column", filter::getColumn);
		TaskWhereOperator op = required(path, "op", filter::getOp);
		if ((column == null) || (op == null)) {
			return;
		}
		String expression = filter.getExpression();
		List<TaskWhereValue> values = filter.getValues();
		filterCount(path, op, expression, values.size());
		AttributeType type = columnType(path + "@column", column, document, query);
		if (expression != null) {
			whereValue(path + AT_EXPRESSION, column, expression, false, type);
		}
		int i = 0;
		for (TaskWhereValue value : values) {
			String at = path + ".value[" + i++ + ']';
			String valueExpression = value.getExpression();
			String text = value.getText();
			if ((valueExpression != null) && (text == null)) {
				whereValue(at + AT_EXPRESSION, column, valueExpression, false, type);
			}
			else if ((text != null) && (valueExpression == null)) {
				whereValue(at, column, text, true, type);
			}
			else {
				problem(at, TaskProblem.FIND, "A value is an expression attribute or plain text, not both or neither");
			}
		}
	}

	/**
	 * Checks the count of a {@code where}'s values for its operator: none for {@code null} and {@code notNull}, one or
	 * more for {@code in}, and one for the others, given by the {@code expression} attribute or by {@code <value>}
	 * children, not both.
	 *
	 * @param path the filter's path; never {@code null}
	 * @param op the operator; never {@code null}
	 * @param expression the {@code expression} attribute, or {@code null}
	 * @param count the count of {@code <value>} children
	 */
	private void filterCount(@Nonnull String path, @Nonnull TaskWhereOperator op, @Nullable String expression, int count) {
		String code = op.code();
		if ((op == TaskWhereOperator.NULL) || (op == TaskWhereOperator.NOT_NULL)) {
			if (expression != null) {
				problem(path + AT_EXPRESSION, TaskProblem.FIND, code + " takes no expression");
			}
			if (count > 0) {
				problem(path + ".value[0]", TaskProblem.FIND, code + " takes no value");
			}
		}
		else if ((expression != null) && (count > 0)) {
			problem(path + AT_EXPRESSION, TaskProblem.FIND, "Give " + code + "'s value by the expression attribute or by values, not both");
		}
		else if ((expression == null) && (count == 0)) {
			problem(path + AT_EXPRESSION,
						TaskProblem.FIND,
						(op == TaskWhereOperator.IN) ?
							"in needs at least one value: an expression attribute, or value children" :
							code + " needs an expression");
		}
		else if ((op != TaskWhereOperator.IN) && (count > 1)) {
			problem(path + ".value[1]", TaskProblem.FIND, code + " takes one value; only in takes several");
		}
	}

	/**
	 * Types one value of a {@code where} in the task mode, and checks the column takes it.
	 *
	 * @param at the value's path; never {@code null}
	 * @param column the column's binding; never {@code null}
	 * @param value the expression, or the plain text; never {@code null}
	 * @param plain whether the value is plain text, which is a literal and is never evaluated
	 * @param type the column's type, or {@code null} when it is not known, which is not checked
	 */
	private void whereValue(@Nonnull String at, @Nonnull String column, @Nonnull String value, boolean plain, @Nullable AttributeType type) {
		Class<?> valueType = String.class;
		if (plain) {
			if (isStored() && UUID.matcher(value).find()) {
				storedBizId(at, STORED_BIZ_ID);
			}
		}
		else {
			valueType = typeOrReport(at, value, currentDocument());
		}
		if (type != null) {
			valueType(at, column, value, valueType, plain || ((valueType == String.class) && (value.indexOf('{') < 0)), type);
		}
	}

	/**
	 * Returns the type of a list {@code find}'s column, reporting a column the document or query does not have.
	 *
	 * @param at the column's path; never {@code null}
	 * @param column the column's binding; never {@code null}
	 * @param document the listed document, or {@code null} for a query or one that did not resolve
	 * @param query the listed query, or {@code null} for a document or one that did not resolve
	 * @return the column's type, or {@code null} when it is not known: an implicit attribute, a column without a
	 * 			binding, or a document or query that did not resolve
	 */
	private @Nullable AttributeType columnType(@Nonnull String at,
												@Nonnull String column,
												@Nullable Document document,
												@Nullable MetaDataQueryDefinition query) {
		if (document != null) {
			TaskBindings.Target target = resolveOrReport(at, document, column);
			return (target == null) ? null : target.type();
		}
		if (query == null) {
			return null;
		}
		if (! hasColumn(query, column)) {
			problem(at, TaskProblem.FIND, "Query " + query.getName() + " has no column " + column);
			return null;
		}
		try {
			Document queried = query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
			return TaskBindings.resolve(customer, queried, column, false).type();
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// a column by name, without a binding, is not an attribute: its type is not known
			return null;
		}
	}

	/**
	 * Checks the one source a {@code forEach} names: an input, a variable or a binding.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param input the input's name, or {@code null}
	 * @param variable the variable's name, or {@code null}
	 * @param binding the binding, or {@code null}
	 * @return the type of an item; never {@code null}
	 */
	private @Nonnull Class<?> forEachSource(@Nonnull String at,
											@Nullable String input,
											@Nullable String variable,
											@Nullable String binding) {
		Class<?> result = Object.class;
		if (input != null) {
			result = forEachInput(at, input);
		}
		if (variable != null) {
			forEachVariable(at, variable);
		}
		if (binding != null) {
			result = String.class;
			forEachBinding(at, binding);
		}
		return result;
	}

	/**
	 * Checks a {@code forEach} over an input: it is a collection input of the task.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param input the input's name; never {@code null}
	 * @return the type of an item; never {@code null}
	 */
	private @Nonnull Class<?> forEachInput(@Nonnull String at, @Nonnull String input) {
		Class<?> type = state.variables.get(input);
		if (type == null) {
			problem(at + AT_INPUT, TaskProblem.INPUT, "There is no input " + input);
		}
		else if (type != List.class) {
			problem(at + AT_INPUT, TaskProblem.FOR_EACH, input + " is not a collection input");
		}
		return Map.class;
	}

	/**
	 * Checks a {@code forEach} over a variable: it is defined here, and may hold a list.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param variable the variable's name; never {@code null}
	 */
	private void forEachVariable(@Nonnull String at, @Nonnull String variable) {
		Class<?> type = state.variables.get(variable);
		if (type == null) {
			problem(at + AT_VARIABLE, TaskProblem.VARIABLE, "There is no variable " + variable + " here");
		}
		else if ((type != Object.class) && (! List.class.isAssignableFrom(type))) {
			problem(at + AT_VARIABLE, TaskProblem.FOR_EACH, variable + IS_A + type.getSimpleName() + ", not a list");
		}
	}

	/**
	 * Checks a {@code forEach} over a grid: the binding is a collection, or a list grid, of the current document.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param binding the grid's binding, or a list grid's query or model name; never {@code null}
	 */
	private void forEachBinding(@Nonnull String at, @Nonnull String binding) {
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		if ((frame != null) && (document != null)) {
			TaskBindings.Target target = resolveOrListGrid(at + AT_BINDING, document, frame, binding).target();
			if (target == null) {
				return;
			}
			if (isCollection(target.type())) {
				onView(at, document, frame, binding, "forEach", AgentViewWidgets::isDataGrid);
			}
			else {
				problem(at + AT_BINDING, TaskProblem.FOR_EACH, binding + " of " + TaskBindings.qualifiedName(document) + " is not a collection");
			}
		}
	}

	/**
	 * Checks a {@code remove} or {@code select}: the binding is a collection, or a list grid, of the current document,
	 * and the row is typed as a bizId. As the engine takes it, a {@code remove} is of a data grid (a list grid's record
	 * is deleted by zooming into it).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param binding the grid's binding, or a list grid's query or model name; never {@code null}
	 * @param row the row expression, or {@code null}
	 * @param remove {@code true} for a {@code remove}, {@code false} for a {@code select}
	 */
	private void grid(@Nonnull String at, @Nonnull String binding, @Nullable String row, boolean remove) {
		Frame frame = current(at);
		Document document = (frame == null) ? null : frame.document();
		if (row != null) {
			refuseLiteralBizId(at + AT_ROW, row);
			expectType(at + AT_ROW, row, document, String.class);
		}
		if ((frame == null) || (document == null)) {
			handlersUnknown();
			return;
		}
		handlers(at, document, frame, binding, ! remove);
		Resolved resolved = resolveOrListGrid(at + AT_BINDING, document, frame, binding);
		TaskBindings.Target target = resolved.target();
		if (target != null) {
			if (isCollection(target.type())) {
				onView(at, document, frame, binding, remove ? "remove" : "select", AgentViewWidgets::isDataGrid);
			}
			else {
				problem(at + AT_BINDING, TaskProblem.BINDING, binding + " of " + TaskBindings.qualifiedName(document) + " is not a grid's collection");
			}
		}
		else if (remove && (resolved.listed() != null)) {
			problem(at + AT_BINDING, TaskProblem.BINDING, binding + " is a list grid, whose record a remove cannot delete: zoom into it and delete it");
		}
	}

	/**
	 * Moves the walk as an {@code add} does.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param binding the data grid's or lookup's binding, or a list grid's query or model name; never {@code null}
	 */
	private void add(@Nonnull String at, @Nonnull Document document, @Nonnull Frame frame, @Nonnull String binding) {
		Resolved resolved = resolveOrListGrid(at + AT_BINDING, document, frame, binding);
		TaskBindings.Target target = resolved.target();
		Document listed = resolved.listed();
		if (target != null) {
			AttributeType type = target.type();
			if (isCollection(type)) {
				onView(at, document, frame, binding, ADD, AgentViewWidgets::isDataGrid);
				AgentViewWidgets widgets = widgets(at, document, frame);
				if ((widgets == null) || (! widgets.isInlineGrid(binding))) {
					push(new Frame(TaskBindings.related(customer, target), false, true));
				}
			}
			else if (isRelation(type)) {
				onView(at, document, frame, binding, ADD, AgentViewWidgets::isLookup);
				push(new Frame(TaskBindings.related(customer, target), false, true));
			}
			else {
				problem(at + AT_BINDING, TaskProblem.BINDING, binding + " of " + TaskBindings.qualifiedName(document) + " is not a grid's collection or a lookup's association to add to");
				push(new Frame(null, false, true));
			}
		}
		else if (listed != null) {
			open(listed, false);
		}
		else {
			push(new Frame(null, false, true));
		}
	}

	/**
	 * Resolves a binding to an attribute of a document, reporting one that does not resolve.
	 *
	 * @param at the binding's path; never {@code null}
	 * @param document the document the binding is on; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the binding's target, or {@code null} (reported) if it does not resolve
	 */
	private @Nullable TaskBindings.Target resolveOrReport(@Nonnull String at, @Nonnull Document document, @Nonnull String binding) {
		try {
			return TaskBindings.resolve(customer, document, binding, false);
		}
		catch (MetaDataException e) {
			problem(at, TaskProblem.BINDING, message(e));
			return null;
		}
	}

	/**
	 * Resolves a grid statement's binding: to an attribute of the document, or else to a list grid of the frame's
	 * view ({@link #listGridDocument}), reporting a binding that is neither.
	 *
	 * @param at the binding's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param binding the binding, or a list grid's query or model name; never {@code null}
	 * @return what the binding resolves to; never {@code null}, and with neither part when it is neither (reported)
	 */
	private @Nonnull Resolved resolveOrListGrid(@Nonnull String at, @Nonnull Document document, @Nonnull Frame frame, @Nonnull String binding) {
		try {
			return new Resolved(TaskBindings.resolve(customer, document, binding, false), null);
		}
		catch (MetaDataException e) {
			return new Resolved(null, listGridDocument(at, document, frame, binding, e));
		}
	}

	/**
	 * Reports a binding that no widget of the frame's agent view offers to a statement, which the engine therefore
	 * refuses {@code notOnView} on every run (D-C). A widget that is there but that a condition may hide or disable is
	 * left to the run.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param statement the statement's element name, for the message; never {@code null}
	 * @param offered whether the view's widgets offer the binding to the statement; never {@code null}
	 */
	private void onView(@Nonnull String at,
							@Nonnull Document document,
							@Nonnull Frame frame,
							@Nonnull String binding,
							@Nonnull String statement,
							@Nonnull BiPredicate<AgentViewWidgets, String> offered) {
		AgentViewWidgets widgets = widgets(at, document, frame);
		if ((widgets != null) && (! offered.test(widgets, binding))) {
			problem(at + AT_BINDING, TaskProblem.BINDING, notOnView(document, binding, statement));
		}
	}

	/**
	 * Reports a {@code set}'s binding that no input widget of the frame's agent view offers (D-C): a field, or a bound
	 * column of the inline grid for a cell; a binding that only a label or progress bar shows is read-only.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param grid the inline grid's binding for a cell, or {@code null} for a field
	 * @param binding the field's binding, or the cell's column's; never {@code null}
	 */
	private void settableOnView(@Nonnull String at, @Nonnull Document document, @Nonnull Frame frame, @Nullable String grid, @Nonnull String binding) {
		AgentViewWidgets widgets = widgets(at, document, frame);
		if (widgets == null) {
			return;
		}
		if (grid != null) {
			if (! widgets.isColumn(grid, binding)) {
				problem(at + AT_BINDING, TaskProblem.BINDING, "Grid " + grid + " of the agent view of " + TaskBindings.qualifiedName(document) + " has no column " + binding + " whose cells a set can use, so every run would be refused there");
			}
		}
		else if (widgets.isDisplay(binding) && (! widgets.isField(binding))) {
			problem(at + AT_BINDING, TaskProblem.BINDING, binding + " is shown read-only on the agent view of " + TaskBindings.qualifiedName(document) + ", by a label or progress bar, so a set of it would be refused on every run");
		}
		else if (! widgets.isField(binding)) {
			problem(at + AT_BINDING, TaskProblem.BINDING, notOnView(document, binding, "set"));
		}
	}

	/**
	 * Says that a binding is on no widget of a document's agent view that a statement can use.
	 *
	 * @param document the view's document; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param statement the statement's element name; never {@code null}
	 * @return the problem's message; never {@code null}
	 */
	private static @Nonnull String notOnView(@Nonnull Document document, @Nonnull String binding, @Nonnull String statement) {
		return "The agent view of " + TaskBindings.qualifiedName(document) + " has no widget for " + binding + " that a " + statement + " can use, so every run would be refused there";
	}

	/**
	 * Resolves a binding that is not an attribute as a list grid of the frame's view: its query's document.
	 *
	 * @param at the binding's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param notAnAttribute why the binding is not an attribute, reported if it is not a list grid either; never
	 * 			{@code null}
	 * @return the list grid's document, or {@code null} (reported) if the view has no such list grid, or the list grid
	 * 			lists a model, whose document only its class knows
	 */
	private @Nullable Document listGridDocument(@Nonnull String at,
													@Nonnull Document document,
													@Nonnull Frame frame,
													@Nonnull String binding,
													@Nonnull MetaDataException notAnAttribute) {
		AgentViewWidgets widgets = widgets(at, document, frame);
		ListGrid grid = (widgets == null) ? null : widgets.listGrid(binding);
		if (grid == null) {
			problem(at, TaskProblem.BINDING, message(notAnAttribute));
			return null;
		}
		String queryName = grid.getQueryName();
		if (queryName == null) {
			problem(at, TaskProblem.BINDING, "List grid " + binding + " lists a model, whose document a task cannot know before it runs: list a query instead");
			return null;
		}
		Module gridModule = TaskBindings.moduleOf(customer, document);
		MetaDataQueryDefinition query = gridModule.getMetaDataQuery(queryName);
		if (query == null) {
			// the view's own validation checks it in generateDomain, but not for a view read only here
			problem(at, TaskProblem.BINDING, "List grid " + binding + " lists " + queryName + ", which is not a query of module " + gridModule.getName());
			return null;
		}
		return document(at, query.getDocumentModule(customer).getName(), query.getDocumentName());
	}

	/**
	 * Resolves a grid's binding on a document to its element document.
	 *
	 * @param at the grid's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param grid the grid's binding; never {@code null}
	 * @return the element document, or {@code null} (reported) if the binding is not a collection
	 */
	private @Nullable Document element(@Nonnull String at, @Nonnull Document document, @Nonnull String grid) {
		TaskBindings.Target target = resolveOrReport(at, document, grid);
		if (target == null) {
			return null;
		}
		if (isCollection(target.type())) {
			return TaskBindings.related(customer, target);
		}
		problem(at, TaskProblem.BINDING, grid + " of " + TaskBindings.qualifiedName(document) + " is not a grid's collection");
		return null;
	}

	/**
	 * Resolves a {@code set}'s binding, which must be a field a value can be set on.
	 *
	 * @param at the binding's path; never {@code null}
	 * @param document the document the binding is on; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the attribute's type, or {@code null} (reported) if the binding is not a settable field
	 */
	private @Nullable AttributeType settable(@Nonnull String at, @Nonnull Document document, @Nonnull String binding) {
		TaskBindings.Target target = resolveOrReport(at, document, binding);
		if (target == null) {
			return null;
		}
		AttributeType type = target.type();
		if (type == null) {
			problem(at, TaskProblem.BINDING, binding + " is an implicit attribute, which cannot be set");
		}
		else if (isCollection(type) || (type == AttributeType.inverseOne)) {
			problem(at, TaskProblem.BINDING, binding + IS_A + type + ", which cannot be set: add or remove its rows");
		}
		else {
			return type;
		}
		return null;
	}

	/**
	 * Notes the holds of the server actions a widget's handlers run, and their effect; a handler's action whose policy
	 * is {@code never} is a problem, as the engine refuses the statement that would run it.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param binding the widget's binding; never {@code null}
	 * @param selecting {@code true} for a {@code select}, whose grid's selected handlers run too
	 */
	private void handlers(@Nonnull String at, @Nonnull Document document, @Nonnull Frame frame, @Nonnull String binding, boolean selecting) {
		handlers(at, document, frame, binding, binding, selecting);
	}

	/**
	 * Notes the holds of the server actions a handler source runs, and their effect, as
	 * {@link #handlers(String, Document, Frame, String, boolean)} does, naming the source in its problems by a label:
	 * for a data grid column's cell, whose source ({@link AgentViewWidgets#cellSource}) is no binding.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param document the current document; never {@code null}
	 * @param frame the current frame; never {@code null}
	 * @param source the handlers' source, a widget's binding or a cell's source; never {@code null}
	 * @param label the source as a problem names it; never {@code null}
	 * @param selecting {@code true} for a {@code select}, whose grid's selected handlers run too
	 */
	private void handlers(@Nonnull String at,
							@Nonnull Document document,
							@Nonnull Frame frame,
							@Nonnull String source,
							@Nonnull String label,
							boolean selecting) {
		AgentViewWidgets widgets = widgets(at, document, frame);
		if (widgets != null) {
			for (String unsupported : widgets.unsupportedActions(source, selecting)) {
				problem(at, TaskProblem.ACTION, label + HANDLER_RUNS + unsupported + ", which agents cannot run");
			}
			for (String className : widgets.serverActions(source, selecting)) {
				handlerActions = true;
				ActionMetaData metaDataAction;
				try {
					metaDataAction = repository().getMetaDataAction(customer, document, className);
				}
				catch (MetaDataException e) {
					problem(at, TaskProblem.ACTION, label + HANDLER_RUNS + className + ", which" + CANNOT_BE_READ + message(e));
					continue;
				}
				if (policy(document, className, metaDataAction) == AgentPolicy.never) {
					problem(at, TaskProblem.ACTION, label + HANDLER_RUNS + className + ", whose agent policy is never: an agent may never run it");
				}
			}
		}
	}

	/**
	 * Notes that a statement that runs a view's handlers is at a place whose record is not known (an {@code onFailure}
	 * before it opens a record, or past a statement that could not be resolved), so that its handlers may run any
	 * server action: {@link TaskScan#handlerActions()} is set, as {@code commitUnknown} takes a save there to commit.
	 */
	private void handlersUnknown() {
		handlerActions = true;
	}

	/**
	 * Reads an action's agent policy, notes a hold and {@code external} for {@code human}, and answers it. A Java
	 * action's policy is read only when {@link #javaActions} is set; one that cannot be read is held, never taken as
	 * {@code allow}.
	 *
	 * @param document the action's document; never {@code null}
	 * @param className the action's class (resource) name; never {@code null}
	 * @param metaDataAction the metadata action of that name, or {@code null} for a Java action
	 * @return the policy, or {@code null} when it was not read
	 */
	private @Nullable AgentPolicy policy(@Nonnull Document document, @Nonnull String className, @Nullable ActionMetaData metaDataAction) {
		AgentPolicy result = null;
		if (metaDataAction != null) {
			AgentPolicy declared = metaDataAction.getAgentPolicy();
			result = (declared == null) ? AgentPolicy.allow : declared;
		}
		else if (javaActions) {
			try {
				result = document.getServerSideAction(customer, className, false).getAgentPolicy();
			}
			catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e) {
				result = AgentPolicy.human;
			}
		}
		if (result == AgentPolicy.human) {
			raise(TaskEffect.external);
			holds.add(new TaskHold(TaskHold.Kind.action, TaskBindings.qualifiedName(document) + '.' + className));
		}
		return result;
	}

	/**
	 * Notes the confirmation text of a built-in action of the record's view.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param top the record's frame; never {@code null}
	 * @param implicitName the action, {@code Save} or {@code OK}; never {@code null}
	 * @param confirmed the statement's {@code confirmed} attribute, or {@code null}
	 */
	private void confirm(@Nonnull String at, @Nonnull Frame top, @Nonnull String implicitName, @Nullable Boolean confirmed) {
		Document document = top.document();
		if (document != null) {
			AgentViewWidgets widgets = widgets(at, document, top);
			confirmText(at, confirmation((widgets == null) ? null : widgets.implicitAction(implicitName)), confirmed);
		}
	}

	/**
	 * Notes a view's confirmation text that a statement meets. In a file task with {@code confirm="none"}, where no
	 * person answers it, the statement must confirm it itself, or the engine refuses it on every run (a stored task
	 * cannot confirm, and needs {@code confirm="human"}, which {@code TaskValidator} checks).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param text the text as plain text, or {@code null} for none
	 * @param confirmed the statement's {@code confirmed} attribute, or {@code null}
	 */
	private void confirmText(@Nonnull String at, @Nullable String text, @Nullable Boolean confirmed) {
		if (text == null) {
			return;
		}
		confirms.add(text);
		if ((! human) && (! isStored()) && (! Boolean.TRUE.equals(confirmed))) {
			problem(at, TaskProblem.CONFIRM, "The view asks \"" + text + "\" here, which no person answers in a task with confirm=\"none\": give the statement confirmed=\"true\", or the task confirm=\"human\"");
		}
	}

	/**
	 * Returns an action's confirmation text, as the engine shows it.
	 *
	 * @param action the action, or {@code null}
	 * @return the text as plain text, or {@code null} for none
	 */
	private static @Nullable String confirmation(@Nullable Action action) {
		String text = (action == null) ? null : action.getLocalisedConfirmationText();
		return (text == null) ? null : OWASP.messageText(text);
	}

	/**
	 * Returns the widgets of the agent UX/UI view the engine shows a frame in: the create view of a record not yet
	 * saved, else the edit view. A document with no view of its own has the repository's scaffolded one; a view that
	 * cannot be read is a problem, reported at the first statement that needs it.
	 *
	 * @param at the path of the statement that needs the view; never {@code null}
	 * @param document the frame's document; never {@code null}
	 * @param frame the frame; never {@code null}
	 * @return the widgets, or {@code null} (reported) if the view cannot be read
	 */
	private @Nullable AgentViewWidgets widgets(@Nonnull String at, @Nonnull Document document, @Nonnull Frame frame) {
		String viewName = frame.persisted() ? ViewType.edit.toString() : ViewType.create.toString();
		String documentName = TaskBindings.qualifiedName(document);
		String key = documentName + '/' + viewName;
		if (views.containsKey(key)) {
			return views.get(key);
		}
		AgentViewWidgets result = null;
		try {
			View view = document.getView(UxUi.AGENT_NAME, customer, viewName);
			result = AgentViewWidgets.of(customer, document, view, UxUi.AGENT_NAME);
		}
		catch (MetaDataException e) {
			problem(at, TaskProblem.VIEW, "The agent " + viewName + " view of " + documentName + CANNOT_BE_READ + message(e));
		}
		views.put(key, result);
		return result;
	}

	/**
	 * Notes the effect of a save of a record: {@code creates} for one a {@code new} or {@code add} made, saved before or
	 * not, else {@code updates} (M10).
	 *
	 * @param top the record's frame; never {@code null}
	 */
	private void commit(@Nonnull Frame top) {
		raise(top.created() ? TaskEffect.creates : TaskEffect.updates);
	}

	/**
	 * Notes the effect of a save at a place the walk does not know ({@code onFailure} before a {@code new} or
	 * {@code open}): the record open there may be any the steps opened, so {@code creates} if the steps make a record,
	 * else {@code updates}.
	 */
	private void commitUnknown() {
		raise(createsRecords ? TaskEffect.creates : TaskEffect.updates);
	}

	/**
	 * Raises the derived effect.
	 *
	 * @param to the effect a statement has; never {@code null}
	 */
	private void raise(@Nonnull TaskEffect to) {
		if (to.compareTo(effect) > 0) {
			effect = to;
		}
	}

	/**
	 * Joins the states of an {@code if}'s branches: a branch that ended in {@code fail} gives way to the other; where
	 * both go on to different documents, reports it and goes on from the first.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param then the state after the then branch; never {@code null}
	 * @param otherwise the state after the else branch (the entry state without one); never {@code null}
	 * @return the state after the statement; never {@code null}
	 */
	private @Nonnull State join(@Nonnull String at, @Nonnull State then, @Nonnull State otherwise) {
		if (then.ended) {
			return otherwise;
		}
		if (otherwise.ended) {
			return then;
		}
		State result = then.copy();
		// a variable is defined after the if only when both branches define it
		result.variables.keySet().retainAll(otherwise.variables.keySet());
		for (Map.Entry<String, Class<?>> variable : result.variables.entrySet()) {
			if (variable.getValue() != otherwise.variables.get(variable.getKey())) {
				variable.setValue(Object.class);
			}
		}
		String thenWhere = then.where();
		String otherwiseWhere = otherwise.where();
		if (! thenWhere.equals(otherwiseWhere)) {
			problem(at, TaskProblem.BRANCHES, "The branches end at different documents, " + thenWhere + " and " + otherwiseWhere + ": the statements after them could not know which they are on");
			return result;
		}
		// the branches have the same conversations and frames: a record is saved after the if only when both saved it
		for (int c = 0; c < result.conversations.size(); c++) {
			List<Frame> conversation = result.conversations.get(c);
			List<Frame> other = otherwise.conversations.get(c);
			for (int f = 0; f < conversation.size(); f++) {
				Frame frame = conversation.get(f);
				conversation.set(f, new Frame(frame.document(), frame.persisted() && other.get(f).persisted(), frame.created()));
			}
		}
		return result;
	}

	/**
	 * Opens a conversation on a record.
	 *
	 * @param document the record's document, or {@code null} when it did not resolve
	 * @param persisted whether the record is saved already
	 */
	private void open(@Nullable Document document, boolean persisted) {
		List<Frame> conversation = new ArrayList<>(4);
		conversation.add(new Frame(document, persisted, ! persisted));
		createsRecords = createsRecords || (! persisted);
		state.conversations.add(conversation);
		state.unknown = false;
	}

	/**
	 * Zooms the current conversation into a frame.
	 *
	 * @param frame the frame; never {@code null}
	 */
	private void push(@Nonnull Frame frame) {
		state.conversations.get(state.conversations.size() - 1).add(frame);
		createsRecords = createsRecords || frame.created();
	}

	/**
	 * Zooms into a frame whose document cannot be known, when the current frame's is not.
	 *
	 * @param frame the current frame, or {@code null} for none (reported, so nothing is pushed)
	 */
	private void pushUnknown(@Nullable Frame frame) {
		if ((frame != null) && (! state.conversations.isEmpty())) {
			push(new Frame(null, true, false));
		}
	}

	/**
	 * Ends the current conversation, if any.
	 */
	private void close() {
		if (! state.conversations.isEmpty()) {
			state.conversations.remove(state.conversations.size() - 1);
		}
	}

	/**
	 * Returns the current conversation, reporting a statement that needs one where there is none.
	 *
	 * @param at the statement's path; never {@code null}
	 * @return the conversation, or {@code null} (reported) if none is open
	 */
	private @Nullable List<Frame> conversation(@Nonnull String at) {
		if (state.conversations.isEmpty()) {
			problem(at, TaskProblem.NO_RECORD, "No record is open here: new or open one first");
			return null;
		}
		return state.conversations.get(state.conversations.size() - 1);
	}

	/**
	 * Returns the current frame, reporting a statement that needs one where there is none.
	 *
	 * @param at the statement's path; never {@code null}
	 * @return the frame, or {@code null} if none is open (reported unless the place is unknown)
	 */
	private @Nullable Frame current(@Nonnull String at) {
		if (state.conversations.isEmpty()) {
			if (! state.unknown) {
				problem(at, TaskProblem.NO_RECORD, "No record is open here: new or open one first");
			}
			return null;
		}
		List<Frame> conversation = state.conversations.get(state.conversations.size() - 1);
		return conversation.get(conversation.size() - 1);
	}

	/**
	 * Returns the current document.
	 *
	 * @return the document, or {@code null} when no record is open or its document is not known
	 */
	private @Nullable Document currentDocument() {
		if (state.conversations.isEmpty()) {
			return null;
		}
		List<Frame> conversation = state.conversations.get(state.conversations.size() - 1);
		return conversation.get(conversation.size() - 1).document();
	}

	/**
	 * Returns the record frame for a save, OK or delete, which the engine refuses below the record.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param action the statement's action, for the message; never {@code null}
	 * @return the record's frame, or {@code null} (reported unless the place is unknown) if there is none or the steps
	 * 			are zoomed in
	 */
	private @Nullable Frame recordFrame(@Nonnull String at, @Nonnull String action) {
		Frame frame = current(at);
		if (frame == null) {
			return null;
		}
		List<Frame> conversation = state.conversations.get(state.conversations.size() - 1);
		if (conversation.size() > 1) {
			problem(at, TaskProblem.ZOOMED_IN, action + " is only at the record, but the steps are zoomed into " + state.where() + ": zoomOut first");
			return null;
		}
		return frame;
	}

	/**
	 * Resolves a module the customer has.
	 *
	 * @param at the path to report at; never {@code null}
	 * @param moduleName the module's name; never {@code null}
	 * @return the module, or {@code null} (reported) if the customer does not have it
	 */
	private @Nullable Module module(@Nonnull String at, @Nonnull String moduleName) {
		for (Module candidate : customer.getModules()) {
			if (moduleName.equals(candidate.getName())) {
				return candidate;
			}
		}
		problem(at, TaskProblem.MODULE, "Customer " + customer.getName() + " has no module " + moduleName);
		return null;
	}

	/**
	 * Resolves a statement's document in its module.
	 *
	 * @param at the statement's path; never {@code null}
	 * @param moduleName the {@code module} attribute, or {@code null} for the task's module
	 * @param documentName the {@code document} attribute; never {@code null}
	 * @return the document, or {@code null} (reported) if it does not resolve
	 */
	private @Nullable Document document(@Nonnull String at, @Nullable String moduleName, @Nonnull String documentName) {
		Module documentModule = (moduleName == null) ? module : module(at + "@module", moduleName);
		if (documentModule == null) {
			return null;
		}
		if (! documentModule.getDocumentRefs().containsKey(documentName)) {
			problem(at + "@document", TaskProblem.DOCUMENT, "Module " + documentModule.getName() + " has no document " + documentName);
			return null;
		}
		// a document the module refers to loads: the module's own validation, which runs first, checks it
		return documentModule.getDocument(customer, documentName);
	}

	/**
	 * Defines a variable from here on.
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param name the variable's name; never {@code null}
	 * @param type its type; never {@code null}
	 */
	private void define(@Nonnull String at, @Nonnull String name, @Nonnull Class<?> type) {
		String reserved = reserved(name);
		if (reserved != null) {
			problem(at, TaskProblem.RESERVED, reserved);
		}
		state.variables.put(name, type);
	}

	/**
	 * Says why an input, output or variable may not have a name: the expression context's own
	 * ({@link TaskExpressionEvaluator#RESERVED_NAMES}), or a fixed function's
	 * ({@link TaskExpressionEvaluator#isFunctionName(String)}), which it would hide. Reported once, at the declaration;
	 * expressions are typed without it.
	 *
	 * @param name the name; never {@code null}
	 * @return the problem's message, or {@code null} if the name may be given
	 */
	static @Nullable String reserved(@Nonnull String name) {
		if (TaskExpressionEvaluator.RESERVED_NAMES.contains(name)) {
			return name + " is reserved for expressions";
		}
		if (TaskExpressionEvaluator.isFunctionName(name)) {
			return name + " is the name of an expression function, which it would hide";
		}
		return null;
	}

	/**
	 * Types an expression and checks it is of a type.
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @param document the current document, or {@code null}
	 * @param expected the type the statement needs; never {@code null}
	 */
	private void expectType(@Nonnull String at, @Nonnull String expression, @Nullable Document document, @Nonnull Class<?> expected) {
		Class<?> type = typeOrReport(at, expression, document);
		if ((type != null) && (! TaskTypes.compatible(expected, type))) {
			problem(at, TaskProblem.TYPE, expression + IS_A + type.getSimpleName() + ", not a " + expected.getSimpleName());
		}
	}

	/**
	 * Types an expression in the task mode, with the variables defined here and {@code bean} as the current document's
	 * fields; a stored task's UUID-shaped literal is reported too (P18).
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @param document the current document, or {@code null}
	 * @return the type, or {@code null} if the expression is refused or cannot be typed (reported)
	 */
	private @Nullable Class<?> typeOrReport(@Nonnull String at, @Nonnull String expression, @Nullable Document document) {
		if (isStored() && UUID.matcher(expression).find()) {
			storedBizId(at, STORED_BIZ_ID);
		}
		try {
			return TaskExpressionEvaluator.typeOf(expression, state.variables, customer, document);
		}
		catch (RefusedExpressionException e) {
			problem(at, TaskProblem.EXPRESSION_REFUSED, expression + " is refused: " + message(e));
		}
		catch (DomainException e) {
			problem(at, TaskProblem.EXPRESSION, expression + " cannot be typed: " + message(e));
		}
		return null;
	}

	/**
	 * Reports a stored task's literal bizId (P18).
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param expression the expression naming a record; never {@code null}
	 */
	private void refuseLiteralBizId(@Nonnull String at, @Nonnull String expression) {
		if (isStored() && (expression.indexOf('{') < 0)) {
			storedBizId(at, "A stored task may not name a record by a literal bizId");
		}
	}

	/**
	 * Reports a stored task's bizId (P18) at an attribute once, as both the literal bizId rule and the UUID rule may
	 * find the same one.
	 *
	 * @param at the attribute's path; never {@code null}
	 * @param message what is wrong; never {@code null}
	 */
	private void storedBizId(@Nonnull String at, @Nonnull String message) {
		for (TaskProblem problem : problems) {
			if (at.equals(problem.path()) && TaskProblem.STORED_BIZ_ID.equals(problem.code())) {
				return;
			}
		}
		problem(at, TaskProblem.STORED_BIZ_ID, message);
	}

	/**
	 * Reports a stored task's {@code confirmed="true"} (P18).
	 *
	 * @param at the statement's path; never {@code null}
	 * @param confirmed the {@code confirmed} attribute, or {@code null}
	 */
	private void refuseConfirmed(@Nonnull String at, @Nullable Boolean confirmed) {
		if (isStored() && Boolean.TRUE.equals(confirmed)) {
			problem(at + "@confirmed", TaskProblem.STORED_CONFIRMED, "A stored task may not confirm a view's confirmation text itself: give the task confirm=\"human\" instead");
		}
	}

	/**
	 * Returns whether the task is kept in the database, where P18's rules apply.
	 *
	 * @return {@code true} for a saved task or an administrator's override
	 */
	private boolean isStored() {
		return store != TaskStore.file;
	}

	/**
	 * Returns the path of the statement being visited.
	 *
	 * @param element the statement's element name; never {@code null}
	 * @return the path, such as {@code steps[2].set}; never {@code null}
	 */
	private @Nonnull String at(@Nonnull String element) {
		return here + '.' + element;
	}

	/**
	 * Reports a problem.
	 *
	 * @param path where it is; never {@code null}
	 * @param code its code; never {@code null}
	 * @param message what it is; never {@code null}
	 */
	private void problem(@Nonnull String path, @Nonnull String code, @Nonnull String message) {
		problems.add(new TaskProblem(path, code, message));
	}

	/**
	 * Returns the repository key of a document's Java action.
	 *
	 * @param document the document; never {@code null}
	 * @param className the action's class name; never {@code null}
	 * @return {@code modules/<module>/<document>/actions/<class>}; never {@code null}
	 */
	private static @Nonnull String actionKey(@Nonnull Document document, @Nonnull String className) {
		return ProvidedRepository.MODULES_NAMESPACE + document.getOwningModuleName() + '/' + document.getName() + '/' +
				ProvidedRepository.ACTIONS_NAMESPACE + className;
	}

	/**
	 * Returns whether a query has a column of a name, as the {@code query} tool names its columns: by binding, or by
	 * name when it has none.
	 *
	 * @param query the query; never {@code null}
	 * @param column the column's name; never {@code null}
	 * @return {@code true} if it has
	 */
	private static boolean hasColumn(@Nonnull MetaDataQueryDefinition query, @Nonnull String column) {
		for (MetaDataQueryColumn candidate : query.getColumns()) {
			String binding = candidate.getBinding();
			if (column.equals((binding == null) ? candidate.getName() : binding)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns whether an attribute type is a relation, which can be zoomed into.
	 *
	 * @param type the type, or {@code null} for an implicit attribute
	 * @return {@code true} for an association, collection or inverse
	 */
	private static boolean isRelation(@Nullable AttributeType type) {
		return isCollection(type) || (type == AttributeType.association) || (type == AttributeType.inverseOne);
	}

	/**
	 * Returns whether an attribute type is a collection, which a grid shows.
	 *
	 * @param type the type, or {@code null} for an implicit attribute
	 * @return {@code true} for a collection or an inverse many
	 */
	private static boolean isCollection(@Nullable AttributeType type) {
		return (type == AttributeType.collection) || (type == AttributeType.inverseMany);
	}

	/**
	 * Returns an exception's message, or its class when it has none.
	 *
	 * @param e the exception; never {@code null}
	 * @return the message; never {@code null}
	 */
	static @Nonnull String message(@Nonnull Exception e) {
		String result = e.getMessage();
		return (result == null) ? e.getClass().getSimpleName() : result;
	}
}
