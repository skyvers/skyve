package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Folds repeated rows into {@code forEach} (R5.2.5): the drafted statements are split at each opener of a grid's row
 * (an {@code add} or a {@code zoomIn}) into groups, each the opener and the statements on its row (an inline row's
 * cells, or up to the {@code zoomOut} back from it); two or more consecutive groups of the same shape on the same grid
 * (the same statements, bindings and kinds of value, whatever the values) become one {@code forEach} over a collection
 * input bound to the grid's collection, each value that differs between groups a column of it. A value the same in
 * every group stays one input outside the loop (a decision: it may be chance). Groups of different shapes, a grid that
 * is not a collection of its document, and groups whose variables later statements use are left as they are, and the
 * first two are decisions. A one-row session is never folded. Folds the top level only.
 *
 * <p>Threading: one per build.
 */
final class DraftFolder {
	/** The decision {@value}: groups folded into a {@code forEach}. */
	static final String FOR_EACH_DECISION = "forEach";
	/** The decision {@value}: groups left unfolded. */
	static final String NOT_FOLDED_DECISION = "notFolded";

	/** The customer whose metadata says what a grid is bound to. */
	private final @Nonnull Customer customer;
	/** The reader, for its decisions and variable names. */
	private final @Nonnull DraftReader reader;
	/** The grids, by conversation and binding, already named in a {@value #NOT_FOLDED_DECISION} decision. */
	private final @Nonnull Set<String> notFolded = new HashSet<>();

	/**
	 * Creates a folder.
	 *
	 * @param customer the customer; never {@code null}
	 * @param reader the reader whose statements are folded; never {@code null}
	 */
	DraftFolder(@Nonnull Customer customer, @Nonnull DraftReader reader) {
		this.customer = customer;
		this.reader = reader;
	}

	/**
	 * Folds the reader's statements.
	 *
	 * @param ops the statements; never {@code null}
	 * @return the statements, folded; never {@code null}
	 */
	@Nonnull List<DraftOp> fold(@Nonnull List<DraftOp> ops) {
		List<DraftOp> result = new ArrayList<>(ops.size());
		int i = 0;
		while (i < ops.size()) {
			DraftOp op = ops.get(i);
			String binding = op.attributes.get(DraftOp.BINDING);
			DraftOp loop = null;
			int length = 0;
			if (binding != null) {
				List<List<DraftOp>> groups = groups(ops, i, binding);
				for (List<DraftOp> group : groups) {
					length += group.size();
				}
				if (groups.size() >= 2) {
					loop = loop(groups, binding, ops.subList(i + length, ops.size()));
				}
			}
			if (loop == null) {
				result.add(op);
				i++;
			}
			else {
				result.add(loop);
				i += length;
			}
		}
		return result;
	}

	/**
	 * Returns the consecutive groups of one grid's rows that start at a statement: each an opener and the statements on
	 * its row, all of the first one's shape.
	 *
	 * @param ops the statements; never {@code null}
	 * @param start where the first group would start
	 * @param binding the statement's grid; never {@code null}
	 * @return the groups; empty unless the statement opens a row
	 */
	private @Nonnull List<List<DraftOp>> groups(@Nonnull List<DraftOp> ops, int start, @Nonnull String binding) {
		List<List<DraftOp>> result = new ArrayList<>();
		DraftOp opener = ops.get(start);
		if (! (DraftOp.ADD.equals(opener.kind) || DraftOp.ZOOM_IN.equals(opener.kind))) {
			return result;
		}
		String shape = null;
		int at = start;
		int end = rowEnd(ops, opener, binding, at);
		while (end >= 0) {
			List<DraftOp> group = ops.subList(at, end + 1);
			String groupShape = shape(group);
			if (shape == null) {
				shape = groupShape;
			}
			else if (! shape.equals(groupShape)) {
				notFolded(opener, binding,
							"The rows added to or opened on " + binding + " are not all the same steps, so the draft repeats them " +
								"one by one: write an <if> in a <forEach>, or a collection input for each kind of row",
							DraftReader.calls(ops.subList(start, end + 1)));
				break;
			}
			result.add(group);
			at = end + 1;
			end = rowEnd(ops, opener, binding, at);
		}
		return result;
	}

	/**
	 * Returns where the row a statement opens ends, when it opens another row of the opener's grid in the opener's
	 * conversation.
	 *
	 * @param ops the statements; never {@code null}
	 * @param opener the first group's opener; never {@code null}
	 * @param binding the opener's grid; never {@code null}
	 * @param at the statement, which may be past the last
	 * @return the row's last statement's index ({@link #end}), or -1 when the statement opens no such row
	 */
	private static int rowEnd(@Nonnull List<DraftOp> ops, @Nonnull DraftOp opener, @Nonnull String binding, int at) {
		if (at >= ops.size()) {
			return -1;
		}
		DraftOp next = ops.get(at);
		if ((! opener.kind.equals(next.kind)) || (! binding.equals(next.attributes.get(DraftOp.BINDING))) ||
				(! Objects.equals(opener.conversation, next.conversation))) {
			return -1;
		}
		return end(ops, at);
	}

	/**
	 * Makes a {@value #NOT_FOLDED_DECISION} decision, once for each grid of a conversation, as each of its rows' openers
	 * looks for groups again.
	 *
	 * @param opener a row's opener; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @param message the decision's message; never {@code null}
	 * @param calls the calls it rests on; never {@code null}
	 */
	private void notFolded(@Nonnull DraftOp opener, @Nonnull String binding, @Nonnull String message, @Nonnull List<Integer> calls) {
		if (notFolded.add(opener.conversation + "#" + binding)) {
			reader.decide(NOT_FOLDED_DECISION, message, calls);
		}
	}

	/**
	 * Returns where a row's group ends: an inline row's last statement that names it, a zoomed row's {@code zoomOut},
	 * or the last statement of the conversation a list grid's row opened.
	 *
	 * @param ops the statements; never {@code null}
	 * @param start the opener
	 * @return the last statement's index, or -1 when the group does not end
	 */
	private static int end(@Nonnull List<DraftOp> ops, int start) {
		int result = inlineEnd(ops, start);
		if (result < 0) {
			result = openedEnd(ops, start);
		}
		if (result < 0) {
			result = zoomEnd(ops, start);
		}
		return result;
	}

	/**
	 * Returns where an inline row's group ends: the last of the statements after it that name the row (an {@code add}
	 * names none, so the next row's {@code add} ends it).
	 *
	 * @param ops the statements; never {@code null}
	 * @param start the opener
	 * @return the last statement's index, or -1 when the opener's next statement sets no cell of its row
	 */
	private static int inlineEnd(@Nonnull List<DraftOp> ops, int start) {
		String variable = ops.get(start).attributes.get(DraftOp.VARIABLE);
		int size = ops.size();
		if ((variable == null) || (start + 1 >= size)) {
			return -1;
		}
		String named = DraftReader.variable(variable);
		DraftOp next = ops.get(start + 1);
		if ((! names(next, named)) || (! next.attributes.containsKey(DraftOp.GRID))) {
			return -1;
		}
		int end = start + 1;
		while (end + 1 < size) {
			DraftOp following = ops.get(end + 1);
			if (! names(following, named)) {
				break;
			}
			end++;
		}
		return end;
	}

	/**
	 * Returns where a list grid's row's group ends: the last statement of the conversation the row opened.
	 *
	 * @param ops the statements; never {@code null}
	 * @param start the opener
	 * @return the last statement's index, or -1 when the opener's next statement is in the opener's conversation
	 */
	private static int openedEnd(@Nonnull List<DraftOp> ops, int start) {
		int size = ops.size();
		if (start + 1 >= size) {
			return -1;
		}
		String opened = ops.get(start + 1).conversation;
		if (Objects.equals(ops.get(start).conversation, opened)) {
			return -1;
		}
		int end = start + 1;
		while ((end + 1 < size) && Objects.equals(opened, ops.get(end + 1).conversation)) {
			end++;
		}
		return end;
	}

	/**
	 * Returns where a zoomed row's group ends: the {@code zoomOut} that leaves it.
	 *
	 * @param ops the statements; never {@code null}
	 * @param start the opener
	 * @return the {@code zoomOut}'s index, or -1 when the row is never left
	 */
	private static int zoomEnd(@Nonnull List<DraftOp> ops, int start) {
		String conversation = ops.get(start).conversation;
		int depth = 1;
		for (int i = start + 1; i < ops.size(); i++) {
			if (Objects.equals(conversation, ops.get(i).conversation)) {
				depth += depth(ops, i);
				if (depth == 0) {
					return i;
				}
			}
		}
		return -1;
	}

	/**
	 * Returns how a statement moves the zoom depth of its conversation: a {@code zoomIn} or an {@code add} that zooms
	 * (one whose next statement does not set its inline cell) goes in, a {@code zoomOut} comes out.
	 *
	 * @param ops the statements; never {@code null}
	 * @param i the statement's index
	 * @return 1, -1 or 0
	 */
	private static int depth(@Nonnull List<DraftOp> ops, int i) {
		DraftOp op = ops.get(i);
		if (DraftOp.ZOOM_OUT.equals(op.kind)) {
			return -1;
		}
		if (DraftOp.ZOOM_IN.equals(op.kind)) {
			return 1;
		}
		if (DraftOp.ADD.equals(op.kind)) {
			String variable = op.attributes.get(DraftOp.VARIABLE);
			DraftOp next = (i + 1 < ops.size()) ? ops.get(i + 1) : null;
			boolean inline = (variable != null) && (next != null) && names(next, DraftReader.variable(variable)) &&
								next.attributes.containsKey(DraftOp.GRID);
			return inline ? 0 : 1;
		}
		return 0;
	}

	/**
	 * Indicates whether a statement has a value that is an expression.
	 *
	 * @param op the statement; never {@code null}
	 * @param expression the expression; never {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean names(@Nonnull DraftOp op, @Nonnull String expression) {
		for (DraftSlot slot : op.slots.values()) {
			if ((slot.kind == DraftSlot.Kind.FIXED) && expression.equals(slot.name)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns a group's shape: each statement's element, attributes and kinds of value, with the variables the group
	 * defines named by where it defines them, never a value.
	 *
	 * @param group the group; never {@code null}
	 * @return the shape; never {@code null}
	 */
	private static @Nonnull String shape(@Nonnull List<DraftOp> group) {
		Map<String, String> local = new HashMap<>();
		for (int i = 0; i < group.size(); i++) {
			String variable = group.get(i).attributes.get(DraftOp.VARIABLE);
			if (variable != null) {
				local.put(DraftReader.variable(variable), "local" + i);
			}
		}
		StringBuilder result = new StringBuilder(256);
		for (DraftOp op : group) {
			shape(op, local, result);
		}
		return result.toString();
	}

	/**
	 * Appends a statement's shape: its element, attributes and kinds of value.
	 *
	 * @param op the statement; never {@code null}
	 * @param local the group's variables, by the expression that reads each, named by where the group defines them;
	 * 				never {@code null}
	 * @param result receives the shape; never {@code null}
	 */
	private static void shape(@Nonnull DraftOp op, @Nonnull Map<String, String> local, @Nonnull StringBuilder result) {
		result.append(op.kind).append('[');
		for (Map.Entry<String, String> attribute : op.attributes.entrySet()) {
			String name = attribute.getKey();
			if (! DraftOp.VARIABLE.equals(name)) {
				result.append(name).append('=').append(attribute.getValue()).append(';');
			}
		}
		for (Map.Entry<String, DraftSlot> slot : op.slots.entrySet()) {
			DraftSlot value = slot.getValue();
			String fixed = (value.kind == DraftSlot.Kind.FIXED) ? local.get(value.name) : null;
			result.append(slot.getKey()).append('=').append((fixed == null) ? value.shape() : fixed).append(';');
		}
		for (DraftOp.Where where : op.wheres) {
			DraftSlot value = where.value();
			result.append(where.column()).append(where.op()).append('=').append((value == null) ? "" : value.shape()).append(';');
		}
		result.append(']');
	}

	/**
	 * Folds groups into one {@code forEach} over a collection input bound to the grid's collection, if the grid is one
	 * and no later statement uses a variable a group defines.
	 *
	 * @param groups the groups, two or more, of one shape; never {@code null}
	 * @param binding the grid; never {@code null}
	 * @param later the statements after them; never {@code null}
	 * @return the {@code forEach}, or {@code null} when they cannot be folded
	 */
	private @Nullable DraftOp loop(@Nonnull List<List<DraftOp>> groups, @Nonnull String binding, @Nonnull List<DraftOp> later) {
		List<DraftOp> first = groups.get(0);
		DraftOp opener = first.get(0);
		List<DraftOp> all = new ArrayList<>();
		for (List<DraftOp> group : groups) {
			all.addAll(group);
		}
		List<Integer> calls = DraftReader.calls(all);
		if (usedLater(all, later)) {
			return null;
		}
		String module = opener.module;
		String document = opener.document;
		if ((module == null) || (document == null) || (! isCollection(module, document, binding))) {
			notFolded(opener, binding,
						groups.size() + " rows of the same steps on " + binding + " are repeated one by one: " + binding +
							" is not a collection of " + document + ", which a collection input needs",
						calls);
			return null;
		}
		DraftSlot collection = DraftSlot.newCollection(module, document, binding, reader.newVariable(singular(binding)));
		for (int g = 0; g < groups.size(); g++) {
			collection.items.add(new ArrayList<>());
		}
		List<String> same = new ArrayList<>();
		columns(groups, collection, same);
		DraftOp result = new DraftOp(DraftOp.FOR_EACH, opener.call, module, document, opener.conversation);
		result.slot(DraftOp.FOR_EACH, collection);
		result.body.addAll(first);
		result.calls.clear();
		result.calls.addAll(calls);
		reader.decide(FOR_EACH_DECISION,
						groups.size() + " rows of the same steps on " + binding + " are folded into a <forEach> over the collection input " +
							binding + ", an item per row with the values that differed between them" +
							(same.isEmpty() ? "" : "; " + String.join(", ", same) + " had the same value in every row, so each is one input outside the loop " +
								"(make it a column if it can differ)"),
						calls);
		return result;
	}

	/**
	 * Makes each input value of the groups a column of the collection, unless it is the same in every group (and not
	 * {@code personal}), when the first group's input stays outside the loop; the first group's statements, which
	 * become the loop's body, read each column through the loop's variable.
	 *
	 * @param groups the groups; never {@code null}
	 * @param collection the collection input; never {@code null}
	 * @param same receives the names of the values that are the same in every group; never {@code null}
	 */
	private static void columns(@Nonnull List<List<DraftOp>> groups, @Nonnull DraftSlot collection, @Nonnull List<String> same) {
		List<DraftOp> first = groups.get(0);
		for (int i = 0; i < first.size(); i++) {
			slotColumns(groups, i, collection, same);
			whereColumns(groups, i, collection, same);
		}
	}

	/**
	 * Makes each input value a statement of the first group sets a column of the collection, as {@link #columns} does.
	 *
	 * @param groups the groups; never {@code null}
	 * @param i the statement's index in each group
	 * @param collection the collection input; never {@code null}
	 * @param same receives the names of the values that are the same in every group; never {@code null}
	 */
	private static void slotColumns(@Nonnull List<List<DraftOp>> groups, int i, @Nonnull DraftSlot collection, @Nonnull List<String> same) {
		for (Map.Entry<String, DraftSlot> entry : groups.get(0).get(i).slots.entrySet()) {
			DraftSlot slot = entry.getValue();
			if (slot.kind == DraftSlot.Kind.INPUT) {
				String name = entry.getKey();
				List<Object> values = new ArrayList<>(groups.size());
				for (List<DraftOp> group : groups) {
					values.add(group.get(i).slots.get(name).value);
				}
				DraftSlot column = column(collection, slot, values, same);
				if (column != null) {
					entry.setValue(column);
				}
			}
		}
	}

	/**
	 * Makes each input value of a list {@code find}'s terms in the first group a column of the collection, as
	 * {@link #columns} does.
	 *
	 * @param groups the groups; never {@code null}
	 * @param i the statement's index in each group
	 * @param collection the collection input; never {@code null}
	 * @param same receives the names of the values that are the same in every group; never {@code null}
	 */
	private static void whereColumns(@Nonnull List<List<DraftOp>> groups, int i, @Nonnull DraftSlot collection, @Nonnull List<String> same) {
		List<DraftOp.Where> wheres = groups.get(0).get(i).wheres;
		for (int w = 0; w < wheres.size(); w++) {
			DraftOp.Where where = wheres.get(w);
			DraftSlot slot = where.value();
			if ((slot != null) && (slot.kind == DraftSlot.Kind.INPUT)) {
				List<Object> values = new ArrayList<>(groups.size());
				for (List<DraftOp> group : groups) {
					// the groups have the first one's shape, so each term has an input value where its first has
					DraftSlot value = group.get(i).wheres.get(w).value();
					values.add((value == null) ? null : value.value);
				}
				DraftSlot column = column(collection, slot, values, same);
				if (column != null) {
					wheres.set(w, new DraftOp.Where(where.column(), where.op(), column));
				}
			}
		}
	}

	/**
	 * Makes one input value a column of the collection, unless it is the same in every group and not {@code personal}.
	 *
	 * @param collection the collection input; never {@code null}
	 * @param slot the first group's input; never {@code null}
	 * @param values each group's value, in order; never {@code null}
	 * @param same receives the input's name when it is the same in every group; never {@code null}
	 * @return the column's slot, or {@code null} when the input stays outside the loop
	 */
	private static @Nullable DraftSlot column(@Nonnull DraftSlot collection,
												@Nonnull DraftSlot slot,
												@Nonnull List<Object> values,
												@Nonnull List<String> same) {
		Object firstValue = values.get(0);
		boolean equal = true;
		for (Object value : values) {
			equal = equal && Objects.equals(firstValue, value);
		}
		if (equal && (! slot.personal)) {
			same.add(slot.name);
			return null;
		}
		collection.columns.add(slot);
		for (int g = 0; g < values.size(); g++) {
			collection.items.get(g).add(values.get(g));
		}
		return DraftSlot.newColumn(collection, slot);
	}

	/**
	 * Indicates whether a later statement uses a variable the groups define.
	 *
	 * @param groups the groups' statements; never {@code null}
	 * @param later the statements after them; never {@code null}
	 * @return {@code true} if one does
	 */
	private static boolean usedLater(@Nonnull List<DraftOp> groups, @Nonnull List<DraftOp> later) {
		for (DraftOp op : groups) {
			String variable = op.attributes.get(DraftOp.VARIABLE);
			if (variable != null) {
				String expression = DraftReader.variable(variable);
				for (DraftOp after : later) {
					if (names(after, expression)) {
						return true;
					}
				}
			}
		}
		return false;
	}

	/**
	 * Indicates whether a binding is a collection of a document.
	 *
	 * @param module the document's module; never {@code null}
	 * @param document the document; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return {@code true} if it is
	 */
	private boolean isCollection(@Nonnull String module, @Nonnull String document, @Nonnull String binding) {
		try {
			Attribute attribute = customer.getModule(module).getDocument(customer, document).getPolymorphicAttribute(customer, binding);
			return (attribute != null) && (attribute.getAttributeType() == AttributeType.collection);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			return false;
		}
	}

	/**
	 * Returns a name for one item of a collection: its name without a final {@code s}, else with {@code Item}.
	 *
	 * @param collection the collection's name; never {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String singular(@Nonnull String collection) {
		return ((collection.length() > 1) && collection.endsWith("s") && (! collection.endsWith("ss"))) ?
				collection.substring(0, collection.length() - 1) :
				collection + "Item";
	}
}
