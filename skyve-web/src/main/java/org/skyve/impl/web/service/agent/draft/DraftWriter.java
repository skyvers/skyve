package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskAddStatement;
import org.skyve.impl.metadata.task.TaskCallStatement;
import org.skyve.impl.metadata.task.TaskCallWith;
import org.skyve.impl.metadata.task.TaskCancelStatement;
import org.skyve.impl.metadata.task.TaskDeleteStatement;
import org.skyve.impl.metadata.task.TaskFindStatement;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskGetStatement;
import org.skyve.impl.metadata.task.TaskNewStatement;
import org.skyve.impl.metadata.task.TaskOkStatement;
import org.skyve.impl.metadata.task.TaskOpenStatement;
import org.skyve.impl.metadata.task.TaskRemoveStatement;
import org.skyve.impl.metadata.task.TaskSaveStatement;
import org.skyve.impl.metadata.task.TaskSelectStatement;
import org.skyve.impl.metadata.task.TaskSetStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.metadata.task.TaskUnresolvedStatement;
import org.skyve.impl.metadata.task.TaskWhere;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.task.TaskZoomOutStatement;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Writes drafted statements as a task (R5.2.2, steps 7 and 9): names each candidate input (unique among the inputs
 * and variables, and never a reserved name), declares it bound to its attribute or typed, declares each collection
 * input with its columns as nested inputs, and writes each statement, a value always as an expression: an input's or
 * variable's <code>{el:name}</code>, a column's <code>{el:var.name}</code>, or the saver's own identity. A statement's
 * {@code module} is written only when it is not the task's. Keeps the session's value of each input, for a replay.
 *
 * <p>Threading: one per build.
 */
final class DraftWriter {
	/** The task's module. */
	private final @Nonnull String module;
	/** The names given so far: the variables', then the inputs'. */
	private final @Nonnull Set<String> names;
	/** Each column's name in its collection, by its slot. */
	private final @Nonnull Map<DraftSlot, String> columnNames = new IdentityHashMap<>();
	/** The inputs, in the order the statements first use them. */
	private final @Nonnull List<TaskInput> inputs = new ArrayList<>();
	/** The session's value of each input, by name: a collection's a list of its items, each by column name. */
	final @Nonnull Map<String, Object> values = new LinkedHashMap<>();
	/** The names of the inputs whose values are {@code personal} or stricter. */
	final @Nonnull Set<String> personal = new LinkedHashSet<>();

	/**
	 * Creates a writer.
	 *
	 * @param module the task's module; never {@code null}
	 * @param variables the names of the variables the statements define; never {@code null}
	 */
	DraftWriter(@Nonnull String module, @Nonnull Set<String> variables) {
		this.module = module;
		this.names = new HashSet<>(variables);
	}

	/**
	 * Writes the statements into a task's inputs and steps.
	 *
	 * @param task the task, whose inputs and steps are set; never {@code null}
	 * @param ops the statements; never {@code null}
	 */
	void write(@Nonnull TaskMetaData task, @Nonnull List<DraftOp> ops) {
		TaskStatements steps = new TaskStatements();
		statements(ops, steps.getStatements());
		task.getInputs().addAll(inputs);
		task.setSteps(steps);
	}

	/**
	 * Returns the inputs' names, in order.
	 *
	 * @return the names; never {@code null}
	 */
	@Nonnull List<String> inputNames() {
		List<String> result = new ArrayList<>(inputs.size());
		for (TaskInput input : inputs) {
			result.add(input.getName());
		}
		return result;
	}

	/**
	 * Writes statements.
	 *
	 * @param ops the statements; never {@code null}
	 * @param result receives them; never {@code null}
	 */
	private void statements(@Nonnull List<DraftOp> ops, @Nonnull List<TaskStatement> result) {
		for (DraftOp op : ops) {
			result.add(statement(op));
		}
	}

	/**
	 * Writes one statement.
	 *
	 * @param op the statement; never {@code null}
	 * @return it; never {@code null}
	 */
	@SuppressWarnings("java:S1151") // one case per element, each a few setters
	private @Nonnull TaskStatement statement(@Nonnull DraftOp op) {
		Map<String, String> attributes = op.attributes;
		switch (op.kind) {
			case DraftOp.NEW -> {
				TaskNewStatement result = new TaskNewStatement();
				result.setDocument(Objects.requireNonNull(attributes.get(DraftOp.DOCUMENT_ATTRIBUTE)));
				result.setModule(module(attributes.get(DraftOp.MODULE_ATTRIBUTE)));
				return result;
			}
			case DraftOp.OPEN -> {
				TaskOpenStatement result = new TaskOpenStatement();
				result.setDocument(Objects.requireNonNull(attributes.get(DraftOp.DOCUMENT_ATTRIBUTE)));
				result.setModule(module(attributes.get(DraftOp.MODULE_ATTRIBUTE)));
				result.setBizId(expression(op, DraftOp.BIZ_ID));
				return result;
			}
			case DraftOp.SET -> {
				TaskSetStatement result = new TaskSetStatement();
				result.setGrid(attributes.get(DraftOp.GRID));
				result.setRow(op.slots.containsKey(DraftOp.ROW) ? expression(op, DraftOp.ROW) : null);
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setExpression(expression(op, DraftOp.EXPRESSION));
				return result;
			}
			case DraftOp.GET -> {
				TaskGetStatement result = new TaskGetStatement();
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setVariable(Objects.requireNonNull(attributes.get(DraftOp.VARIABLE)));
				return result;
			}
			case DraftOp.FIND -> {
				return find(op);
			}
			case DraftOp.ADD -> {
				TaskAddStatement result = new TaskAddStatement();
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setVariable(attributes.get(DraftOp.VARIABLE));
				return result;
			}
			case DraftOp.ZOOM_IN -> {
				TaskZoomInStatement result = new TaskZoomInStatement();
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setRow(op.slots.containsKey(DraftOp.ROW) ? expression(op, DraftOp.ROW) : null);
				return result;
			}
			case DraftOp.SELECT -> {
				TaskSelectStatement result = new TaskSelectStatement();
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setRow(op.slots.containsKey(DraftOp.ROW) ? expression(op, DraftOp.ROW) : null);
				return result;
			}
			case DraftOp.REMOVE -> {
				TaskRemoveStatement result = new TaskRemoveStatement();
				result.setBinding(Objects.requireNonNull(attributes.get(DraftOp.BINDING)));
				result.setRow(expression(op, DraftOp.ROW));
				return result;
			}
			case DraftOp.ACTION -> {
				TaskActionStatement result = new TaskActionStatement();
				result.setName(Objects.requireNonNull(attributes.get(DraftOp.NAME)));
				return result;
			}
			case DraftOp.CALL_STATEMENT -> {
				return call(op);
			}
			case DraftOp.FOR_EACH -> {
				return forEach(op);
			}
			case DraftOp.UNRESOLVED -> {
				TaskUnresolvedStatement result = new TaskUnresolvedStatement();
				result.setStep(Objects.requireNonNull(attributes.get(DraftOp.STEP)));
				result.setReason(Objects.requireNonNull(attributes.get(DraftOp.REASON)));
				return result;
			}
			default -> {
				return simple(op.kind);
			}
		}
	}

	/**
	 * Writes a statement with no attributes.
	 *
	 * @param kind its element; never {@code null}
	 * @return it; never {@code null}
	 * @throws IllegalStateException for an element the reader does not make
	 */
	private static @Nonnull TaskStatement simple(@Nonnull String kind) {
		switch (kind) {
			case DraftOp.SAVE -> {
				return new TaskSaveStatement();
			}
			case DraftOp.OK -> {
				return new TaskOkStatement();
			}
			case DraftOp.DELETE -> {
				return new TaskDeleteStatement();
			}
			case DraftOp.CANCEL -> {
				return new TaskCancelStatement();
			}
			case DraftOp.ZOOM_OUT -> {
				return new TaskZoomOutStatement();
			}
			default -> throw new IllegalStateException("No statement is drafted as " + kind);
		}
	}

	/**
	 * Writes a {@code find}: a lookup's by text, or a list's by its terms.
	 *
	 * @param op the statement; never {@code null}
	 * @return it; never {@code null}
	 */
	private @Nonnull TaskFindStatement find(@Nonnull DraftOp op) {
		Map<String, String> attributes = op.attributes;
		TaskFindStatement result = new TaskFindStatement();
		result.setBinding(attributes.get(DraftOp.BINDING));
		result.setSearch(op.slots.containsKey(DraftOp.SEARCH) ? expression(op, DraftOp.SEARCH) : null);
		result.setModule(module(attributes.get(DraftOp.MODULE_ATTRIBUTE)));
		result.setDocument(attributes.get(DraftOp.DOCUMENT_ATTRIBUTE));
		result.setQuery(attributes.get(DraftOp.QUERY));
		result.setVariable(Objects.requireNonNull(attributes.get(DraftOp.VARIABLE)));
		for (DraftOp.Where term : op.wheres) {
			TaskWhere where = new TaskWhere();
			where.setColumn(term.column());
			where.setOp(term.op());
			DraftSlot value = term.value();
			if (value != null) {
				where.setExpression(expression(value));
			}
			result.getWhere().add(where);
		}
		return result;
	}

	/**
	 * Writes a {@code call}, each of its {@code with}s from an input.
	 *
	 * @param op the statement; never {@code null}
	 * @return it; never {@code null}
	 */
	private @Nonnull TaskCallStatement call(@Nonnull DraftOp op) {
		TaskCallStatement result = new TaskCallStatement();
		result.setTask(Objects.requireNonNull(op.attributes.get(DraftOp.TASK)));
		for (Map.Entry<String, DraftSlot> slot : op.slots.entrySet()) {
			String key = slot.getKey();
			if (key.startsWith(DraftOp.WITH)) {
				TaskCallWith with = new TaskCallWith();
				with.setInput(key.substring(DraftOp.WITH.length()));
				with.setExpression(expression(slot.getValue()));
				result.getWith().add(with);
			}
		}
		return result;
	}

	/**
	 * Writes a {@code forEach} over a collection input, declaring the input with its columns.
	 *
	 * @param op the statement; never {@code null}
	 * @return it; never {@code null}
	 */
	private @Nonnull TaskForEachStatement forEach(@Nonnull DraftOp op) {
		DraftSlot collection = Objects.requireNonNull(op.slots.get(DraftOp.FOR_EACH));
		String name = unique(collection.name, names);
		TaskInput input = new TaskInput();
		input.setName(name);
		input.setModule(module(collection.module));
		input.setDocument(collection.document);
		input.setAttribute(collection.attribute);
		input.setRequired(Boolean.TRUE);
		Set<String> nested = new HashSet<>();
		for (DraftSlot column : collection.columns) {
			String columnName = unique(column.name, nested);
			columnNames.put(column, columnName);
			TaskInput item = new TaskInput();
			item.setName(columnName);
			if (column.attribute == null) {
				item.setType(column.type);
			}
			else {
				item.setAttribute(column.attribute);
			}
			input.getInputs().add(item);
			if (column.personal) {
				personal.add(name);
			}
		}
		inputs.add(input);
		List<Map<String, Object>> items = new ArrayList<>(collection.items.size());
		for (List<Object> item : collection.items) {
			Map<String, Object> value = new LinkedHashMap<>();
			for (int i = 0; i < collection.columns.size(); i++) {
				value.put(columnNames.get(collection.columns.get(i)), item.get(i));
			}
			items.add(value);
		}
		values.put(name, items);
		TaskForEachStatement result = new TaskForEachStatement();
		result.setInput(name);
		result.setVar(collection.variable);
		statements(op.body, result.getStatements());
		return result;
	}

	/**
	 * Returns the expression of a statement's value.
	 *
	 * @param op the statement; never {@code null}
	 * @param key the attribute the value fills; never {@code null}
	 * @return the expression; never {@code null}
	 */
	private @Nonnull String expression(@Nonnull DraftOp op, @Nonnull String key) {
		return expression(Objects.requireNonNull(op.slots.get(key), key));
	}

	/**
	 * Returns the expression of a value, declaring its input when it is one.
	 *
	 * @param slot the value; never {@code null}
	 * @return the expression; never {@code null}
	 */
	private @Nonnull String expression(@Nonnull DraftSlot slot) {
		switch (slot.kind) {
			case FIXED -> {
				return slot.name;
			}
			case COLUMN -> {
				DraftSlot collection = Objects.requireNonNull(slot.collection);
				return DraftReader.variable(collection.variable + '.' + columnNames.get(Objects.requireNonNull(slot.column)));
			}
			case INPUT -> {
				return DraftReader.variable(input(slot));
			}
			default -> throw new IllegalStateException("A collection is not a value");
		}
	}

	/**
	 * Declares a candidate input, which only one statement uses (a session's value is never shared between statements).
	 *
	 * @param slot the input; never {@code null}
	 * @return its name; never {@code null}
	 */
	private @Nonnull String input(@Nonnull DraftSlot slot) {
		String result = unique(slot.name, names);
		TaskInput input = new TaskInput();
		input.setName(result);
		String attribute = slot.attribute;
		if (attribute == null) {
			input.setType(slot.type);
		}
		else {
			input.setModule(module(slot.module));
			input.setDocument(slot.document);
			input.setAttribute(attribute);
		}
		input.setRequired(Boolean.TRUE);
		inputs.add(input);
		values.put(result, slot.value);
		if (slot.personal) {
			personal.add(result);
		}
		return result;
	}

	/**
	 * Returns a module to write: {@code null} for the task's own.
	 *
	 * @param name the module, or {@code null}
	 * @return it, or {@code null}
	 */
	private @Nullable String module(@Nullable String name) {
		return module.equals(name) ? null : name;
	}

	/**
	 * Returns a name not given yet and not reserved, and gives it.
	 *
	 * @param base the name to start from, a binding's last part taken if it is dotted; never {@code null}
	 * @param given the names given so far, added to; never {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String unique(@Nonnull String base, @Nonnull Set<String> given) {
		String start = DraftReader.nameStart(base);
		String result = start;
		int suffix = 2;
		while (! given.add(result)) {
			result = start + suffix++;
		}
		return result;
	}
}
